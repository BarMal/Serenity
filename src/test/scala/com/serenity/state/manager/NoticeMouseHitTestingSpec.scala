package com.serenity.state.manager

import java.awt.Font
import java.io.StringWriter

import com.serenity.keystroke.events.MouseClick
import com.serenity.lsp.LspEffect
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, LspQueueEffect, NoticeReducer}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, RendererEntryPoints}
import com.serenity.ui.tui.{TerminalEmulator, TerminalInputDecoder, TerminalRenderSurface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A click on a question notice's action answers it, a click elsewhere on the notice focuses it, and a click outside a
  * focused notice leaves it. The rows are read back from the overlay the renderer paints from, so the hit-test and the
  * picture cannot drift apart; the GUI sends a pixel position as well as a cell and the TUI sends the cell alone, and
  * both are exercised.
  */
class NoticeMouseHitTestingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val promptId = NoticePromptId(4)
  private val actions  = List("Import build", "Not now", "Never")

  private val font = Font(Font.MONOSPACED, Font.PLAIN, 12)

  private def render(state: AppState, viewport: ViewportSize): TerminalEmulator =
    val writer  = new StringWriter()
    val surface = new TerminalRenderSurface(viewport.width, viewport.height, writer, CellMetrics.cellUnit)
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      viewport,
      FontSpec.fromAwt(font),
      FontSpec.fromAwt(font),
      CellMetrics.cellUnit,
      None,
      TestMeasure.renderCaches()
    )
    surface.flush()
    TerminalEmulator.blank(viewport.width, viewport.height).consume(writer.toString)

  /** The strip on a window of `viewport` cells: wide enough for the choices to sit beside the keys that answer them, or
    * too narrow, so they take a row of their own. The cells a click lands on are read off what the terminal paints.
    */
  final private class Scenario(val viewport: ViewportSize):

    val unfocused: AppState =
      val base = AppState.initial
      val notice = Notice(
        NoticeLevel.Info,
        "Scala language server: New build detected.",
        prompt = Some(NoticePrompt(promptId, actions))
      )
      NoticeReducer.shown(base.copy(runtime = base.runtime.copy(viewportSize = Some(viewport))), notice, 0L)

    val focused: AppState = NoticeReducer.focusToggled(unfocused)

    val scene: AuthoritativeUiScene = AuthoritativeUiScene(TestMeasure.wrapCache())

    val surfaceId: SurfaceId = unfocused.runtime.uiSurfaces.last.id

    private val screen = render(unfocused, viewport)

    private def cellOf(text: String): (Int, Int) =
      screen.find(text).getOrElse(fail(s"nothing painted says '$text':\n${screen.render}"))

    def actionCell(index: Int): (Int, Int) =
      val (col, row) = cellOf(actions(index))
      (col + 1, row)

    def messageCell: (Int, Int) = cellOf("New build detected.")

    def pixelClick(cell: (Int, Int)): MouseClick =
      val metrics = MouseHitTestGeometry.floatingCellMetrics(unfocused)
      MouseClick(
        cell._1,
        cell._2,
        pixelX = Some(metrics.toPixelX(cell._1) + 1),
        pixelY = Some(metrics.toPixelY(cell._2) + 1)
      )

    def click(state: AppState, event: MouseClick): (com.serenity.state.reducers.ReducerResult, Boolean) =
      MouseTransition.run(state)(NoticeMouseHitTesting.click(event, state, scene))

  private val scenarios: List[(String, Scenario)] =
    List(
      "choices beside the keys on a wide window"    -> Scenario(ViewportSize(120, 30)),
      "choices on their own row on a narrow window" -> Scenario(ViewportSize(80, 24))
    )

  private val clickForms: List[(String, (Scenario, (Int, Int)) => MouseClick)] =
    List(
      "a terminal cell"  -> ((_, cell) => MouseClick(cell._1, cell._2)),
      "a pixel position" -> ((scenario, cell) => scenario.pixelClick(cell))
    )

  private def answers(effect: AppEffect): Option[Option[Int]] =
    effect match
      case AppEffect.LspQueue(LspQueueEffect.Enqueue(LspEffect.MessageRequestAnswered(`promptId`, chosen))) =>
        Some(chosen)
      case _ => None

  for
    (layout, scenario) <- scenarios
    (form, at)         <- clickForms
  do
    s"A click on $form over an action, $layout," should "answer with that action, focused or not" in {
      for (state, label) <- List(scenario.unfocused -> "unfocused", scenario.focused -> "focused") do
        for action <- actions.indices do
          val (result, claimed) = scenario.click(state, at(scenario, scenario.actionCell(action)))
          withClue(s"$label, action $action: ") {
            claimed shouldBe true
            result.effects.flatMap(answers) shouldBe List(Some(action))
            NoticeReducer.visible(result.state) shouldBe empty
            result.state.persisted.focus shouldBe scenario.unfocused.persisted.focus
          }
    }

    s"A click on $form over the message, $layout," should "focus the question without answering it" in {
      val (result, claimed) = scenario.click(scenario.unfocused, at(scenario, scenario.messageCell))

      claimed shouldBe true
      result.effects shouldBe empty
      result.state.persisted.focus shouldBe Focus.Surface(scenario.surfaceId)
    }

    it should "leave a focused question focused" in {
      val (result, claimed) = scenario.click(scenario.focused, at(scenario, scenario.messageCell))

      claimed shouldBe true
      result.state.persisted.focus shouldBe Focus.Surface(scenario.surfaceId)
    }

  private val narrow = Scenario(ViewportSize(80, 24))

  "A click outside a focused question" should "leave focus and be left for the editor to handle" in {
    val (result, claimed) = narrow.click(narrow.focused, MouseClick(1, 1))

    claimed shouldBe false
    result.state.persisted.focus shouldBe narrow.unfocused.persisted.focus
    NoticeReducer.visible(result.state).flatMap(_.prompt).map(_.id) shouldBe List(promptId)
    result.effects shouldBe empty
  }

  "A click outside an unfocused question" should "change nothing and be left for the editor" in {
    val (result, claimed) = narrow.click(narrow.unfocused, MouseClick(1, 1))

    claimed shouldBe false
    result.state should be theSameInstanceAs narrow.unfocused
    result.effects shouldBe empty
  }

  "A notice that asks nothing" should "not claim a click" in {
    val told = NoticeReducer.shown(
      AppState.initial.copy(runtime = AppState.initial.runtime.copy(viewportSize = Some(narrow.viewport))),
      Notice(NoticeLevel.Error, "Couldn't save."),
      0L
    )

    narrow.click(told, MouseClick(10, 22))._2 shouldBe false
  }

  "A click on the strip beside a choice" should "focus the question rather than answer it" in {
    val wide     = Scenario(ViewportSize(120, 30))
    val (col, _) = wide.actionCell(2)
    val (_, row) = wide.actionCell(2)

    val (result, claimed) = wide.click(wide.unfocused, MouseClick(col + 40, row))

    claimed shouldBe true
    result.effects shouldBe empty
    result.state.persisted.focus shouldBe Focus.Surface(wide.surfaceId)
  }

  "A click the terminal reports" should "answer the action under it, the same as a click in the window" in {
    val (col, row) = narrow.actionCell(1)
    val bytes      = s"\u001b[<0;${col + 1};${row + 1}m".getBytes("US-ASCII")
    val decoded    = TerminalInputDecoder.decode(bytes)

    val clicks = decoded.tokens.collect { case TerminalInputDecoder.DecodedToken.Mouse(event: MouseClick) => event }
    clicks shouldBe List(MouseClick(col, row))
    narrow.click(narrow.unfocused, clicks.head)._1.effects.flatMap(answers) shouldBe List(Some(1))
  }
