package com.serenity.ui.tui

import java.awt.Font
import java.io.StringWriter

import com.serenity.config.{AppConfig, MarkdownViewMode}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{
  AppState,
  Buffer,
  BufferId,
  EditorPane,
  Focus,
  PaneId,
  PanelId,
  SurfaceContent,
  Viewport
}
import com.serenity.testkit.AwtFonts
import com.serenity.ui.layout.{CellMetrics, Layout, PanelPosition, ViewportSize}
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.theme.Theme
import com.serenity.{DockedPanelFixtures, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Read mode in the terminal shows a Markdown document as it reads: markers take no cells, styling becomes SGR, rules
  * and tables are drawn in box characters and a link stays as written.
  */
class TuiMarkdownReadModeSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val font     = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val viewport = ViewportSize(70, 16)
  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)
  private val theme    = Theme.dark

  private val document =
    """# Chapter
      |Some **bold** and *slanted* and ~~gone~~ and `code` text.
      |
      |---
      |
      || a | bb |
      ||---|----|
      || ccc | d |
      |
      |See [docs](https://x.example) here.""".stripMargin

  private def stateOf(mode: MarkdownViewMode, liveInTerminal: Boolean = false): AppState =
    val base = Buffer.fromString(bufferId, document)
    val buffer = base.copy(
      document = base.document.copy(language = Some(LanguageId.Markdown)),
      viewport = Viewport.default.copy(visibleLines = viewport.height, visibleColumns = viewport.width)
    )
    val initial = AppState.initial(AppConfig.conventional)
    initial.copy(
      runtime = initial.runtime.copy(viewportSize = Some(viewport)),
      persisted = initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId),
        theme = theme,
        config = AppConfig.conventional
          .withSyntaxHighlighting(true)
          .withMarkdownViewMode(mode)
          .withMarkdownLiveInTerminal(liveInTerminal)
      )
    )

  private def render(mode: MarkdownViewMode): TerminalEmulator = renderState(stateOf(mode))

  private def renderState(state: AppState): TerminalEmulator =
    val writer  = new StringWriter()
    val surface = new TerminalRenderSurface(viewport.width, viewport.height, writer, CellMetrics.cellUnit)
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      viewport,
      AwtFonts.spec(font),
      AwtFonts.spec(font),
      CellMetrics.cellUnit,
      None,
      RenderCaches.create()
    )
    surface.flush()
    TerminalEmulator.blank(viewport.width, viewport.height).consume(writer.toString)

  private def at(screen: TerminalEmulator, text: String) =
    val (col, row) = screen.find(text).getOrElse(fail(s"no '$text' on screen:\n${screen.render}"))
    screen.cellAt(col, row)

  private def rowOf(screen: TerminalEmulator, text: String): String =
    screen
      .rowsContaining(text)
      .headOption
      .map(screen.rowText)
      .getOrElse(fail(s"no '$text' on screen:\n${screen.render}"))

  private def occurrences(screen: TerminalEmulator, text: String): Int =
    screen.rows.map(_.sliding(text.length).count(_ == text)).sum

  private lazy val read = render(MarkdownViewMode.Read)

  "Read mode in the terminal" should "hide a heading's hashes and set the heading bold" in
    withClue(read.render) {
      read.find("# Chapter") shouldBe None
      at(read, "Chapter").style.isBold shouldBe true
    }

  it should "hide inline markers and keep the text they wrap in place" in
    withClue(read.render) {
      read.find("Some bold and slanted and gone and code text.") should not be empty
      read.find("*") shouldBe None
      read.find("`") shouldBe None
    }

  it should "style strong, emphasis, struck and code text through SGR" in
    withClue(read.render) {
      at(read, "bold").style.isBold shouldBe true
      at(read, "slanted").style.isItalic shouldBe true
      at(read, "gone").style.isStrikethrough shouldBe true
      at(read, "code").bg shouldBe theme.panel.background
      at(read, "Some").style shouldBe at(read, "text.").style
    }

  it should "draw a thematic break as a row of box lines" in
    withClue(read.render) {
      read.find("---") shouldBe None
      read.rowsContaining("─" * 20) should not be empty
    }

  it should "line a table's cells up between box-drawn pipes" in
    withClue(read.render) {
      val header = rowOf(read, "bb")
      val body   = rowOf(read, "ccc")

      header should not include "|"
      body should not include "|"
      header.indexOf("│", header.indexOf("a")) shouldBe body.indexOf("│", body.indexOf("ccc"))
    }

  it should "show a link as written" in
    withClue(read.render) {
      read.find("See [docs](https://x.example) here.") should not be empty
    }

  "Live preview in the terminal" should "show markers on the caret's line only when the terminal setting is on" in {
    val live = renderState(stateOf(MarkdownViewMode.LivePreview, liveInTerminal = true))
    withClue(live.render) {
      live.find("# Chapter") should not be empty
      live.find("Some bold and slanted and gone and code text.") should not be empty
    }
    val off = render(MarkdownViewMode.LivePreview)
    withClue(off.render) {
      off.find("Some **bold** and *slanted* and ~~gone~~ and `code` text.") should not be empty
    }
  }

  "Source mode in the terminal" should "keep every marker where it was written" in {
    val source = render(MarkdownViewMode.Source)
    withClue(source.render) {
      source.find("# Chapter") should not be empty
      source.find("Some **bold** and *slanted* and ~~gone~~ and `code` text.") should not be empty
      source.find("---") should not be empty
      source.find("| a | bb |") should not be empty
    }
  }

  "The docked preview in the terminal" should "show the document as it reads beside its source" in {
    val docked = renderState(
      DockedPanelFixtures.dock(
        stateOf(MarkdownViewMode.SplitPreview),
        PanelId.MarkdownPreview.surfaceId,
        SurfaceContent.MarkdownPreview(bufferId, "notes.md"),
        PanelPosition.Right,
        60
      )
    )
    withClue(docked.render) {
      docked.find("Preview:") should not be empty
      occurrences(docked, "# Chapter") shouldBe 1
      occurrences(docked, "Chapter") shouldBe 2
    }
  }
