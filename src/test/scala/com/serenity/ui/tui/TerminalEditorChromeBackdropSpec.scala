package com.serenity.ui.tui

import java.io.StringWriter

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, LineNumberDivider, PaneHeaderStyle, StatusLineColors, StatusLinePlacement}
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Buffer, BufferId, EditorPane, Focus, PaneId}
import com.serenity.testkit.{NamedColours, TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{
  CellMetrics,
  Layout,
  SplitAxis,
  ViewportSize,
  WorkspaceNode,
  WorkspaceNodeId,
  WorkspaceTree
}
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.theme.Theme
import com.serenity.{ChromeOn, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The editor's own chrome -- line-number gutter, pinned status gutter, inactive pane header, raw-source markdown lens
  * -- paints the theme's opaque panel colour, even under a theme whose background is the terminal's own, while the
  * gutter divider and the active pane's highlighted header keep their deliberate contrast.
  */
class TerminalEditorChromeBackdropSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val font = TestFontSpecs.logical("Monospaced", 12f)
  private val transparent =
    Theme.dark.copy(background = RenderColor.fromRgba(0, 0, 0, 0), margin = RenderColor.fromRgba(0, 0, 0, 0))
  private val viewport = ViewportSize(60, 16)
  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private def sameRgb(cell: RenderColor, expected: RenderColor): Boolean =
    (cell.argb & 0xffffff) == (expected.argb & 0xffffff)
  private def isPanel(color: RenderColor): Boolean = sameRgb(color, transparent.panel.background)
  private def isPanelOrEditor(color: RenderColor): Boolean =
    isPanel(color) || color == TerminalEmulator.TransparentBackground

  private def render(state: AppState): TerminalEmulator =
    val writer  = new StringWriter()
    val surface = new TerminalRenderSurface(viewport.width, viewport.height, writer, CellMetrics.cellUnit)
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      viewport,
      font,
      font,
      CellMetrics.cellUnit,
      None,
      TestMeasure.renderCaches()
    )
    surface.flush()
    TerminalEmulator.blank(viewport.width, viewport.height).consume(writer.toString)

  private def editorState(
    theme: Theme,
    config: AppConfig = ChromeOn.config,
    text: String = "alpha\nbeta\ngamma",
    configureBuffer: Buffer => Buffer = identity
  ): AppState =
    val initial = AppState.initial(ChromeOn.config)
    initial.copy(
      persisted = initial.persisted.copy(
        buffers = Map(bufferId -> configureBuffer(Buffer.fromString(bufferId, text))),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId),
        theme = theme,
        config = config
      )
    )

  private def lineNumberCell(screen: TerminalEmulator): (Int, Int) =
    val (alphaCol, row) = screen.find("alpha").getOrElse(fail(screen.render))
    val digitCol        = screen.rowText(row).take(alphaCol).lastIndexOf('1')
    withClue(s"no line number before 'alpha':\n${screen.render}\n")(digitCol should be >= 0)
    (digitCol, row)

  "the line-number gutter in the TUI under a transparent theme" should
    "paint the opaque panel colour, keeping its divider" in {
      val screen =
        render(editorState(transparent, ChromeOn.config.withLineNumberDivider(LineNumberDivider.Stripe)))

      val (digitCol, row) = lineNumberCell(screen)
      val (alphaCol, _)   = screen.find("alpha").getOrElse(fail(screen.render))
      withClue(screen.render)(isPanel(screen.cellAt(digitCol, row).bg) shouldBe true)
      val gutterBackgrounds = (0 until alphaCol).map(col => screen.cellAt(col, row).bg)
      withClue(s"$gutterBackgrounds\n${screen.render}\n")(
        gutterBackgrounds.exists(sameRgb(_, transparent.panelBorder)) shouldBe true
      )
      gutterBackgrounds.filterNot(sameRgb(_, transparent.panelBorder)).foreach(bg => isPanelOrEditor(bg) shouldBe true)
    }

  "the line-number gutter in the TUI under an opaque theme" should "keep the theme's panel colour" in {
    val theme  = Theme.dark
    val screen = render(editorState(theme))

    val (digitCol, row) = lineNumberCell(screen)
    sameRgb(screen.cellAt(digitCol, row).bg, theme.panel.background) shouldBe true
  }

  "the pinned status gutter in the TUI under a transparent theme" should "paint the opaque panel colour" in {
    val config = ChromeOn.config.withStatusLinePlacement(StatusLinePlacement.Pinned)
    val screen = render(editorState(transparent, config))

    val lastRow = viewport.height - 1
    withClue(screen.render)(screen.rowText(lastRow).trim should not be empty)
    (0 until viewport.width).foreach { col =>
      withClue(s"cell ($col, $lastRow):\n${screen.render}\n")(isPanel(screen.cellAt(col, lastRow).bg) shouldBe true)
    }
  }

  it should "keep a background it was explicitly configured with" in {
    val config = ChromeOn.config
      .withStatusLinePlacement(StatusLinePlacement.Pinned)
      .withStatusLineColors(StatusLineColors(background = Some(NamedColours.Blue)))
    val screen = render(editorState(transparent, config))

    sameRgb(screen.cellAt(viewport.width - 1, viewport.height - 1).bg, NamedColours.Blue) shouldBe true
  }

  /** Two panes, "Buffer 1" active above "Buffer 2". */
  private def stackedPanes(style: PaneHeaderStyle): AppState =
    val secondPane   = PaneId(1)
    val secondBuffer = BufferId(2)
    val single       = editorState(transparent, ChromeOn.config.withPaneHeaderStyle(style))
    val layout       = single.persisted.layout
    single.copy(persisted =
      single.persisted.copy(
        buffers = single.persisted.buffers + (secondBuffer -> Buffer.fromString(secondBuffer, "delta")),
        bufferOrder = List(bufferId, secondBuffer),
        layout = layout.copy(
          editorPanes = layout.editorPanes + (secondPane -> EditorPane.withBuffer(secondPane, secondBuffer)),
          // Stacked, so the inactive pane's header has a row of its own: side by side, the active header spans the
          // workspace and covers it.
          workspaceTree = Some(
            WorkspaceTree(
              WorkspaceNode.Split(
                WorkspaceNodeId("split"),
                SplitAxis.Vertical,
                0.5,
                WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), paneId),
                WorkspaceNode.Leaf(WorkspaceNodeId("editor-1"), secondPane)
              )
            )
          )
        )
      )
    )

  private def headerCell(screen: TerminalEmulator, title: String): (Int, Int) =
    // Row 0 is the tab strip, which names both buffers too.
    screen.rows.zipWithIndex
      .collectFirst { case (line, row) if row > 0 && line.contains(title) => (line.indexOf(title), row) }
      .getOrElse(fail(s"no '$title' header:\n${screen.render}"))

  "pane headers in the TUI under a transparent theme" should
    "paint an inactive header in the panel colour while the active one keeps its highlight" in {
      val screen = render(stackedPanes(PaneHeaderStyle.Filled))

      val (activeCol, activeRow)     = headerCell(screen, "Buffer 1")
      val (inactiveCol, inactiveRow) = headerCell(screen, "Buffer 2")
      withClue(screen.render)(
        sameRgb(screen.cellAt(activeCol, activeRow).bg, transparent.highlighted.background) shouldBe true
      )
      withClue(screen.render)(isPanel(screen.cellAt(inactiveCol, inactiveRow).bg) shouldBe true)
      // The line-number divider runs through the header row and keeps its own colour.
      (0 until viewport.width)
        .filterNot(col => sameRgb(screen.cellAt(col, inactiveRow).bg, transparent.panelBorder))
        .foreach { col =>
          withClue(s"cell ($col, $inactiveRow) ${screen.cellAt(col, inactiveRow).bg}:\n${screen.render}\n")(
            isPanelOrEditor(screen.cellAt(col, inactiveRow).bg) shouldBe true
          )
        }
    }

  it should "leave quiet headers on the page, with the active one's title bold and underlined" in {
    val screen                     = render(stackedPanes(PaneHeaderStyle.Quiet))
    val (activeCol, activeRow)     = headerCell(screen, "Buffer 1")
    val (inactiveCol, inactiveRow) = headerCell(screen, "Buffer 2")
    val (current, idle)            = (screen.cellAt(activeCol, activeRow), screen.cellAt(inactiveCol, inactiveRow))

    withClue(screen.render) {
      List(current, idle).foreach(_.bg shouldBe TerminalEmulator.TransparentBackground)
      (current.style.isBold, current.style.isUnderlined) shouldBe (true, true)
      (idle.style.isBold, idle.style.isUnderlined) shouldBe (false, false)
    }
  }
end TerminalEditorChromeBackdropSpec
