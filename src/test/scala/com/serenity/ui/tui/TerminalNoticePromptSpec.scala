package com.serenity.ui.tui

import java.awt.Font
import java.io.StringWriter

import com.serenity.config.HotkeyAction
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Focus, Notice, NoticeLevel, NoticePrompt, NoticePromptId}
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, RendererEntryPoints}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A notice that asks a question (#1847) paints its actions side by side on the strip, marks the highlighted one, and
  * names the keys that answer it.
  */
class TerminalNoticePromptSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val font     = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val viewport = ViewportSize(80, 24)

  private def render(state: AppState): TerminalEmulator =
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

  private val promptId = NoticePromptId(1)

  private def unfocused(highlighted: Option[Int]): AppState =
    val notice = Notice(
      NoticeLevel.Info,
      "Scala language server: New build detected.",
      prompt = Some(NoticePrompt(promptId, List("Import build", "Not now"), highlighted))
    )
    val base = AppState.initial
    NoticeReducer.shown(base.copy(runtime = base.runtime.copy(viewportSize = Some(viewport))), notice, 0L)

  "A question notice in the TUI" should "paint its message, its actions side by side, and the keys that answer it" in {
    val screen = render(asked(None))

    val (_, messageRow) = screen.find("New build detected.").getOrElse(fail(screen.render))
    screen.find("Import build").map(_._2) shouldBe Some(messageRow + 1)
    screen.find("Not now").map(_._2) shouldBe Some(messageRow + 1)
    screen.find("left/right choose, enter confirm, esc dismiss").map(_._2) shouldBe Some(messageRow + 1)
    screen.find("Info").map(_._2) shouldBe Some(messageRow)
  }

  it should "mark the highlighted action" in {
    val screen = render(asked(Some(1)))

    screen.find("[ Not now ]") should not be empty
    screen.find("[ Import build ]") shouldBe empty
    screen.find("Import build") should not be empty
  }

  /** A question with focus, the state the key hints below are for. */
  private def asked(highlighted: Option[Int]): AppState =
    val state = unfocused(highlighted)
    state.pushFocus(Focus.Surface(state.runtime.uiSurfaces.last.id))

  "An unfocused question notice in the TUI" should "name the key that focuses it instead of the keys that answer it" in {
    val screen = render(unfocused(None))

    screen.find("F6 to answer") should not be empty
    screen.find("left/right choose") shouldBe empty
  }

  it should "show the key it is rebound to" in {
    val state  = unfocused(None)
    val config = state.persisted.config.withHotkeyOverride(HotkeyAction.FocusNotice, "ctrl+k")
    val screen = render(state.copy(persisted = state.persisted.copy(config = config)))

    screen.find("Ctrl+K to answer") should not be empty
    screen.find("F6 to answer") shouldBe empty
  }

  it should "keep its frame the same size as when focused, so focusing does not move the actions" in {
    val before = render(unfocused(None))
    val after  = render(asked(None))

    before.find("Import build").map(_._2) shouldBe after.find("Import build").map(_._2)
    before.find("Info").map(_._2) shouldBe after.find("Info").map(_._2)
  }

  it should "write its unfocused and focused screens as text when NOTICE_SCREENSHOTS_DIR is set" in
    sys.env.get("NOTICE_SCREENSHOTS_DIR").foreach { directory =>
      val target = java.nio.file.Path.of(directory)
      java.nio.file.Files.createDirectories(target)
      java.nio.file.Files.writeString(target.resolve("tui-unfocused.txt"), render(unfocused(None)).render)
      java.nio.file.Files.writeString(target.resolve("tui-focused.txt"), render(asked(Some(0))).render)
    }
