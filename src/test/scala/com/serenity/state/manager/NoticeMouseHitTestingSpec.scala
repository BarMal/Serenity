package com.serenity.state.manager

import com.serenity.keystroke.events.MouseClick
import com.serenity.lsp.LspEffect
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, LspQueueEffect, NoticeReducer}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{SurfaceContentRowKind, SurfaceContentRowSlot, ViewportSize}
import com.serenity.ui.renderer.OverlayViewModel
import com.serenity.ui.tui.TerminalInputDecoder
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A click on a question notice's action answers it, a click elsewhere on the notice focuses it, and a click outside a
  * focused notice leaves it. The rows are read back from the overlay the renderer paints from, so the hit-test and the
  * picture cannot drift apart; the GUI sends a pixel position as well as a cell and the TUI sends the cell alone, and
  * both are exercised.
  */
class NoticeMouseHitTestingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(80, 24)
  private val promptId = NoticePromptId(4)

  private val unfocused: AppState =
    val base = AppState.initial
    val notice = Notice(
      NoticeLevel.Info,
      "Scala language server: New build detected.",
      prompt = Some(NoticePrompt(promptId, List("Import build", "Not now", "Never")))
    )
    NoticeReducer.shown(base.copy(runtime = base.runtime.copy(viewportSize = Some(viewport))), notice, 0L)

  private val focused: AppState = NoticeReducer.focusToggled(unfocused)

  private val scene = AuthoritativeUiScene(TestMeasure.wrapCache())

  private val surfaceId = unfocused.runtime.uiSurfaces.last.id

  private val view =
    OverlayViewModel
      .fromState(unfocused, scene.forState(unfocused, viewport))
      .cornerStack
      .find(_.surfaceId.contains(surfaceId))
      .getOrElse(fail("the question was not painted"))

  private val slots: List[SurfaceContentRowSlot] = view.contentRowSlots

  private def rowOf(item: Int): Int =
    slots
      .collectFirst { case SurfaceContentRowSlot(SurfaceContentRowKind.Item(index), y) if index == item => y }
      .getOrElse(fail(s"no painted row for item $item"))

  // Rows are the wrapped message lines and then one per action; the header is painted above them.
  private val messageRows = slots.count(_.kind.isInstanceOf[SurfaceContentRowKind.Item]) - 3
  private val inside      = view.rect.x + view.rect.width / 2

  private def cellClick(row: Int, col: Int = inside): MouseClick = MouseClick(col, row)

  private def pixelClick(row: Int, col: Int = inside): MouseClick =
    val metrics = MouseHitTestGeometry.floatingCellMetrics(unfocused)
    MouseClick(
      col,
      row,
      pixelX = Some(metrics.toPixelX(col) + 1),
      pixelY = Some(metrics.toPixelY(row) + 1)
    )

  private def click(state: AppState, event: MouseClick): (com.serenity.state.reducers.ReducerResult, Boolean) =
    MouseTransition.run(state)(NoticeMouseHitTesting.click(event, state, scene))

  private val clickForms: List[(String, Int => MouseClick)] =
    List("a terminal cell" -> (row => cellClick(row)), "a pixel position" -> (row => pixelClick(row)))

  private def answers(effect: AppEffect): Option[Option[Int]] =
    effect match
      case AppEffect.LspQueue(LspQueueEffect.Enqueue(LspEffect.MessageRequestAnswered(`promptId`, chosen))) =>
        Some(chosen)
      case _ => None

  for (form, at) <- clickForms do
    s"A click on $form over an action" should "answer with that action, focused or not" in {
      for (state, label) <- List(unfocused -> "unfocused", focused -> "focused") do
        for action <- 0 until 3 do
          val (result, claimed) = click(state, at(rowOf(messageRows + action)))
          withClue(s"$label, action $action: ") {
            claimed shouldBe true
            result.effects.flatMap(answers) shouldBe List(Some(action))
            NoticeReducer.visible(result.state) shouldBe empty
            result.state.persisted.focus shouldBe unfocused.persisted.focus
          }
    }

    s"A click on $form over the message" should "focus the question without answering it" in {
      val (result, claimed) = click(unfocused, at(rowOf(0)))

      claimed shouldBe true
      result.effects shouldBe empty
      result.state.persisted.focus shouldBe Focus.Surface(surfaceId)
    }

    it should "leave a focused question focused" in {
      val (result, claimed) = click(focused, at(rowOf(0)))

      claimed shouldBe true
      result.state.persisted.focus shouldBe Focus.Surface(surfaceId)
    }

  "A click outside a focused question" should "leave focus and be left for the editor to handle" in {
    val (result, claimed) = click(focused, cellClick(row = 1, col = 1))

    claimed shouldBe false
    result.state.persisted.focus shouldBe unfocused.persisted.focus
    NoticeReducer.visible(result.state).flatMap(_.prompt).map(_.id) shouldBe List(promptId)
    result.effects shouldBe empty
  }

  "A click outside an unfocused question" should "change nothing and be left for the editor" in {
    val (result, claimed) = click(unfocused, cellClick(row = 1, col = 1))

    claimed shouldBe false
    result.state should be theSameInstanceAs unfocused
    result.effects shouldBe empty
  }

  "A notice that asks nothing" should "not claim a click" in {
    val told = NoticeReducer.shown(
      AppState.initial.copy(runtime = AppState.initial.runtime.copy(viewportSize = Some(viewport))),
      Notice(NoticeLevel.Error, "Couldn't save."),
      0L
    )

    click(told, cellClick(row = 20))._2 shouldBe false
  }

  "A click the terminal reports" should "answer the action under it, the same as a click in the window" in {
    val row     = rowOf(messageRows + 1)
    val bytes   = s"\u001b[<0;${inside + 1};${row + 1}m".getBytes("US-ASCII")
    val decoded = TerminalInputDecoder.decode(bytes)

    val clicks = decoded.tokens.collect { case TerminalInputDecoder.DecodedToken.Mouse(event: MouseClick) => event }
    clicks shouldBe List(MouseClick(inside, row))
    click(unfocused, clicks.head)._1.effects.flatMap(answers) shouldBe List(Some(1))
  }
