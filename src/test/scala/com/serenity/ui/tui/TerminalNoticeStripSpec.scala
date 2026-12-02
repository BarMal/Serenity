package com.serenity.ui.tui

import java.awt.Font
import java.io.StringWriter

import com.serenity.config.AppConfigOps.*
import com.serenity.config.NoticePlacement
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Focus, Notice, NoticeLevel, NoticePrompt, NoticePromptId}
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, RendererEntryPoints}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The notice strip (#2570 item 9) as the terminal paints it: one strip across the window, the level and the message on
  * its first row, the choices on a row of their own only when they do not fit beside the keys that answer them, and the
  * number of notices waiting behind it.
  */
class TerminalNoticeStripSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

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

  private def stateWith(viewport: ViewportSize, placement: NoticePlacement, notices: Notice*): AppState =
    val base   = AppState.initial
    val config = base.persisted.config.withNoticePlacement(placement).withoutStatusLine
    val empty = base.copy(
      persisted = base.persisted.copy(config = config),
      runtime = base.runtime.copy(viewportSize = Some(viewport))
    )
    notices.foldLeft(empty)((state, notice) => NoticeReducer.shown(state, notice, 0L))

  private val question = Notice(
    NoticeLevel.Info,
    "Scala language server: New build detected.",
    prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now", "Never")))
  )

  private val wide   = ViewportSize(120, 30)
  private val normal = ViewportSize(80, 24)

  "An info notice in the TUI" should "paint its level and message on one row, across the bottom of the window" in {
    val screen = render(stateWith(normal, NoticePlacement.Bottom, Notice(NoticeLevel.Info, "Saved.")), normal)

    val (_, row) = screen.find("Saved.").getOrElse(fail(screen.render))
    row should be >= normal.height - 3
    screen.find("Info").map(_._2) shouldBe Some(row)
  }

  it should "paint along the top edge when the placement is top" in {
    val screen = render(stateWith(normal, NoticePlacement.Top, Notice(NoticeLevel.Info, "Saved.")), normal)

    val (_, row) = screen.find("Saved.").getOrElse(fail(screen.render))
    row should be <= 2
  }

  it should "paint no more than about 120 columns of text on a very wide window" in {
    val huge   = ViewportSize(300, 30)
    val long   = Notice(NoticeLevel.Info, ("word " * 60).trim)
    val screen = render(stateWith(huge, NoticePlacement.Bottom, long), huge)

    val rows = screen.rows.filter(_.contains("word"))
    rows should not be empty
    val spans = rows.map(row => row.lastIndexWhere(_ != ' ') - row.indexWhere(_ != ' ') + 1)
    spans.max should be <= 120
  }

  "A long message" should "wrap onto further rows of the strip" in {
    val message = "Couldn't save notes.md: " + ("the disk is full and nothing more can be written to it. " * 3).trim
    val screen  = render(stateWith(normal, NoticePlacement.Bottom, Notice(NoticeLevel.Error, message)), normal)

    val first = screen.find("Couldn't save notes.md").map(_._2).getOrElse(fail(screen.render))
    screen.find("more can be written").map(_._2).exists(_ > first) shouldBe true
  }

  "Two notices" should "show the newest with a count of the one behind it" in {
    val screen = render(
      stateWith(
        normal,
        NoticePlacement.Bottom,
        Notice(NoticeLevel.Info, "Session restored."),
        Notice(NoticeLevel.Warning, "Couldn't back up this session.")
      ),
      normal
    )

    screen.find("Couldn't back up this session.") should not be empty
    screen.find("Session restored.") shouldBe empty
    screen.find("+1 more") should not be empty
  }

  it should "show no count when nothing is waiting" in {
    val screen = render(stateWith(normal, NoticePlacement.Bottom, Notice(NoticeLevel.Info, "Saved.")), normal)

    screen.find("more") shouldBe empty
  }

  "A question in the TUI" should "put the key that answers it on the message row and its choices under it" in {
    val screen = render(stateWith(wide, NoticePlacement.Bottom, question), wide)

    val (_, row) = screen.find("New build detected.").getOrElse(fail(screen.render))
    screen.find("F6 to answer").map(_._2) shouldBe Some(row)
    screen.find("Import build").map(_._2) shouldBe Some(row + 1)
    screen.find("Not now").map(_._2) shouldBe Some(row + 1)
    screen.find("Never").map(_._2) shouldBe Some(row + 1)
  }

  it should "put its choices on a second row when they do not fit" in {
    val screen = render(stateWith(normal, NoticePlacement.Bottom, question), normal)

    val (_, choices) = screen.find("Import build").getOrElse(fail(screen.render))
    screen.find("Not now").map(_._2) shouldBe Some(choices)
    screen.find("New build detected.").map(_._2).exists(_ < choices) shouldBe true
    screen.find("F6 to answer").map(_._2).exists(_ > choices) shouldBe true
  }

  it should "mark the highlighted choice once it has focus, and name the keys that answer" in {
    val asked   = stateWith(wide, NoticePlacement.Bottom, question)
    val focused = NoticeReducer.focusToggled(asked)

    focused.persisted.focus shouldBe a[Focus.Surface]
    val screen = render(focused, wide)
    screen.find("[ Import build ]") should not be empty
    screen.find("[ Not now ]") shouldBe empty
    screen.find("left/right choose, enter confirm, esc dismiss") should not be empty
  }

  it should "keep its frame the same size focused or not, so focusing moves nothing" in {
    val asked   = stateWith(wide, NoticePlacement.Bottom, question)
    val focused = NoticeReducer.focusToggled(asked)

    val before = render(asked, wide)
    val after  = render(focused, wide)

    before.find("New build detected.").map(_._2) shouldBe after.find("New build detected.").map(_._2)
    before.find("Import build").map(_._2) shouldBe after.find("Import build").map(_._2)
  }

  it should "show the count of the notices waiting behind it" in {
    val screen = render(
      stateWith(
        wide,
        NoticePlacement.Bottom,
        Notice(NoticeLevel.Info, "Saved."),
        question,
        Notice(NoticeLevel.Error, "Boom.")
      ),
      wide
    )

    screen.find("New build detected.") should not be empty
    screen.find("+2 more") should not be empty
  }
