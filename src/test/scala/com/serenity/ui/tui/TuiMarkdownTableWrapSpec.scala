package com.serenity.ui.tui

import java.awt.Font
import java.io.StringWriter

import com.serenity.TestWorkspaceTrees
import com.serenity.config.{AppConfig, MarkdownViewMode}
import com.serenity.frontend.FrontendCapabilities
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Buffer, BufferId, EditorPane, Focus, PaneId, Viewport}
import com.serenity.testkit.AwtFonts
import com.serenity.ui.layout.{CellMetrics, Layout, ViewportSize}
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A read-mode table wider than its terminal pane shrinks its columns to fit, and a long cell wraps within its own
  * column: the row grows taller, its dividers repeat on every screen row, and the box stays whole.
  */
class TuiMarkdownTableWrapSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val font     = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)
  private val theme    = Theme.dark

  private val notes = "wrote the first published program for a computing machine"

  private val document =
    s"""|Before the table.
       |
       || Name | Notes |
       ||---|---|
       || Ada | $notes |
       |
       |After the table.""".stripMargin

  private def render(width: Int, mode: MarkdownViewMode = MarkdownViewMode.Read, height: Int = 24): TerminalEmulator =
    val viewport = ViewportSize(width, height)
    val base     = Buffer.fromString(bufferId, document)
    val buffer = base.copy(
      document = base.document.copy(language = Some(LanguageId.Markdown)),
      viewport = Viewport.default.copy(visibleLines = viewport.height, visibleColumns = viewport.width)
    )
    val initial = AppState.initial(AppConfig.conventional)
    val state = initial.copy(
      runtime = initial.runtime.copy(viewportSize = Some(viewport), capabilities = FrontendCapabilities.tui()),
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
        config = AppConfig.conventional.withSyntaxHighlighting(true).withMarkdownViewMode(mode)
      )
    )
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

  private def row(screen: TerminalEmulator, text: String): Int =
    screen.rowsContaining(text).headOption.getOrElse(fail(s"no '$text' on screen:\n${screen.render}"))

  /** The box's column lines on screen row `row`, from the box's left edge: the gutter marks a wrapped row with a `│`.
    */
  private def pipesOn(screen: TerminalEmulator, row: Int): Vector[Int] =
    val text = screen.rowText(row)
    val left = screen.find("┌").fold(0)(_._1)
    text.indices.filter(index => index >= left && text(index) == '│').toVector

  "A read-mode table wider than its terminal pane" should "wrap its long cell within its column, keeping the box whole" in {
    val screen = render(width = 44)
    withClue(screen.render) {
      val top    = row(screen, "┌")
      val bottom = row(screen, "└")
      val pipes  = pipesOn(screen, row(screen, "Name"))

      pipes should have size 3
      (top + 1 until bottom).filterNot(_ == row(screen, "├")).foreach(inside => pipesOn(screen, inside) shouldBe pipes)
      val noteRows =
        (row(screen, "Ada") until bottom).map(inside => screen.rowText(inside).substring(pipes(1) + 1, pipes(2)).trim)
      noteRows.size should be > 1
      noteRows.mkString(" ") shouldBe notes
      screen.rowText(top).substring(pipes(0), pipes(2) + 1) should startWith("┌")
      screen.rowText(bottom).charAt(pipes(2)) shouldBe '┘'
      row(screen, "After the table.") should be > bottom
      pipes(2) should be < screen.width
    }
  }

  it should "keep a table that fits on one row per source line" in {
    val screen = render(width = 120)
    withClue(screen.render) {
      row(screen, notes) shouldBe row(screen, "Ada")
    }
  }

  it should "wrap as prose in source mode" in {
    val screen = render(width = 44, MarkdownViewMode.Source)
    withClue(screen.render) {
      screen.find("| Ada |") should not be empty
      screen.find("┌") shouldBe None
    }
  }

  "A table too wide for its columns' minimums" should "shrink them further rather than cut, keeping every word readable" in {
    val screen = render(width = 18, height = 60)
    withClue(screen.render) {
      val top    = row(screen, "┌")
      val bottom = row(screen, "└")
      val pipes  = pipesOn(screen, row(screen, "Ada"))

      screen.rowText(top) should include("┐")
      pipes should have size 3
      (top + 1 until bottom).filterNot(_ == row(screen, "├")).foreach(inside => pipesOn(screen, inside) shouldBe pipes)
      val shown =
        (row(screen, "Ada") until bottom).map(inside => screen.rowText(inside).substring(pipes(1) + 1, pipes(2)))
      shown.mkString.filterNot(_ == ' ') shouldBe notes.filterNot(_ == ' ')
      row(screen, "After the") should be > bottom
    }
  }

  it should "split the room evenly between its columns below their minimums" in {
    val screen = render(width = 14, height = 90)
    withClue(screen.render) {
      val headerRow = row(screen, "Nam")
      val pipes     = pipesOn(screen, headerRow)
      def cells(at: Int) =
        val text = screen.rowText(at)
        (text.substring(pipes(0) + 1, pipes(1)).trim, text.substring(pipes(1) + 1, pipes(2)).trim)

      pipes should have size 3
      pipes(1) - pipes(0) shouldBe pipes(2) - pipes(1)
      cells(headerRow) shouldBe ("Nam", "Not")
      cells(headerRow + 1) shouldBe ("e", "es")
      screen.rowText(row(screen, "┌")) should include("┐")
    }
  }

  "A table whose columns can't fit even at their narrowest" should "be cut at the pane's edge, its box open there" in {
    val screen = render(width = 8, height = 90)
    withClue(screen.render) {
      val top = row(screen, "┌")
      screen.rowText(top) should not include "┐"
      row(screen, "After") should be > row(screen, "└")
      screen.rows.foreach(text => text.length shouldBe 8)
    }
  }
