package com.serenity.ui.tui

import java.awt.Font
import java.io.StringWriter

import com.serenity.config.AppConfigOps.*
import com.serenity.config.NoticePlacement
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Notice, NoticeLevel, NoticePrompt, NoticePromptId}
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, RendererEntryPoints}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** One layout grid for every kind of notice on the strip (#2570 item 9, owner addition 7): the message starts in the
  * same column whatever the level, a wrapped line and the choices line up under it, and the key hint and the count of
  * queued notices end at the same right edge.
  */
class NoticeStripGridSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val font = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val wide = ViewportSize(120, 30)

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

  private def stateWith(viewport: ViewportSize, notices: Notice*): AppState =
    val base   = AppState.initial
    val config = base.persisted.config.withNoticePlacement(NoticePlacement.Bottom).withoutStatusLine
    val empty = base.copy(
      persisted = base.persisted.copy(config = config),
      runtime = base.runtime.copy(viewportSize = Some(viewport))
    )
    notices.foldLeft(empty)((state, notice) => NoticeReducer.shown(state, notice, 0L))

  private def column(screen: TerminalEmulator, text: String): Int =
    screen.find(text).map(_._1).getOrElse(fail(s"'$text' not painted:\n${screen.render}"))

  private def rightEdge(screen: TerminalEmulator, text: String): Int = column(screen, text) + text.length - 1

  private val question = Notice(
    NoticeLevel.Info,
    "Scala language server: New build detected.",
    prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now", "Never")))
  )

  "The message of a notice" should "start in the same column whatever its level" in {
    val columns = List(
      NoticeLevel.Info    -> "Saved the notes.",
      NoticeLevel.Warning -> "Backup is late.",
      NoticeLevel.Error   -> "Disk is full."
    ).map((level, text) => column(render(stateWith(wide, Notice(level, text)), wide), text))

    columns.distinct.size shouldBe 1
    columns.head should be > "Warning".length
  }

  "A wrapped message" should "continue in the column its first line started in" in {
    val narrow  = ViewportSize(60, 24)
    val message = "Couldn't save notes.md: " + ("the disk is full and nothing more can be written to it. " * 2).trim
    val screen  = render(stateWith(narrow, Notice(NoticeLevel.Error, message)), narrow)

    val (start, row) = screen.find("Couldn't").getOrElse(fail(screen.render))
    val next         = screen.rowText(row + 1)
    val continued    = next.indexWhere(_.isLetter)
    continued shouldBe start
  }

  "The choices of a question" should "start under the message, not under the level" in {
    val screen = render(stateWith(wide, question), wide)

    column(screen, "Import build") - 2 shouldBe column(screen, "Scala language server")
  }

  "The key hint and the queue count" should "end at the same right edge, whichever row they are on" in {
    val asked  = render(stateWith(wide, question), wide)
    val queued = render(stateWith(wide, Notice(NoticeLevel.Info, "Saved."), Notice(NoticeLevel.Info, "Again.")), wide)

    val hintEdge  = rightEdge(asked, "F6 to answer")
    val countEdge = rightEdge(queued, "+1 more")
    hintEdge shouldBe countEdge
    hintEdge should be >= wide.width - 6
  }

  "A question with a notice queued behind it" should "end its count at the edge, the key hint just before it" in {
    val alone  = render(stateWith(wide, Notice(NoticeLevel.Info, "Saved."), Notice(NoticeLevel.Info, "Again.")), wide)
    val screen = render(stateWith(wide, question, Notice(NoticeLevel.Info, "Saved.")), wide)

    rightEdge(screen, "+1 more") shouldBe rightEdge(alone, "+1 more")
    rightEdge(screen, "F6 to answer") should be < column(screen, "+1 more")
    screen.find("F6 to answer").map(_._2) shouldBe screen.find("+1 more").map(_._2)
  }

  "The rows of a question" should "run message, then choices" in {
    val screen = render(stateWith(wide, question), wide)

    val messageRow = screen.find("Scala language server").map(_._2).getOrElse(fail(screen.render))
    screen.find("Import build").map(_._2) shouldBe Some(messageRow + 1)
  }

  private val dismissable = Notice(NoticeLevel.Error, "Disk is full.", hint = Some("esc dismiss"))

  "The hint and the count of a one-line notice" should "sit on its message row at the right edge" in {
    val screen = render(stateWith(wide, Notice(NoticeLevel.Info, "Saved."), dismissable), wide)

    val row = screen.find("Disk is full.").map(_._2).getOrElse(fail(screen.render))
    screen.find("esc dismiss").map(_._2) shouldBe Some(row)
    screen.find("+1 more").map(_._2) shouldBe Some(row)
    rightEdge(screen, "+1 more") should be >= wide.width - 6
  }

  they should "drop to a row of their own, still at the right edge, when the message leaves no room" in {
    val long   = Notice(NoticeLevel.Error, "word " * 21 + "end", hint = Some("esc dismiss"))
    val screen = render(stateWith(wide, long), wide)

    val messageRow = screen.find("Error").map(_._2).getOrElse(fail(screen.render))
    screen.find("esc dismiss").map(_._2) shouldBe Some(messageRow + 1)
    rightEdge(screen, "esc dismiss") should be >= wide.width - 6
  }

  "The key hint of a question" should "sit on the message row when there is room beside it" in {
    val screen = render(stateWith(wide, question), wide)

    val row = screen.find("Scala language server").map(_._2).getOrElse(fail(screen.render))
    screen.find("F6 to answer").map(_._2) shouldBe Some(row)
    screen.find("Import build").map(_._2) shouldBe Some(row + 1)
  }

  "The focused hint of a question" should "end at the right edge, as the other hints do" in {
    val reference = render(stateWith(wide, Notice(NoticeLevel.Info, "Saved."), dismissable), wide)
    val focused   = render(NoticeReducer.focusToggled(stateWith(wide, question)), wide)

    rightEdge(focused, "left/right choose, enter confirm, esc dismiss") shouldBe rightEdge(reference, "+1 more")
  }
