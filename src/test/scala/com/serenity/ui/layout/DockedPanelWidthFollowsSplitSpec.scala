package com.serenity.ui.layout

import java.awt.Font
import java.io.StringWriter

import com.serenity.config.AppConfig
import com.serenity.frontend.FrontendCapabilities
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.tui.{TerminalEmulator, TerminalRenderSurface}
import com.serenity.{DockedPanelFixtures, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A docked panel's width follows its split in a narrow terminal too (#2871). The editor keeps its full minimum only
  * while the window is at least twice that wide; below that it gives way down to a floor of [[NarrowWindowEditorFloor]]
  * cells, so a 70-cell terminal's preview is not pinned at a dozen cells. The GUI keeps the editor's full minimum at
  * any width, as `PinnedPanelLayoutSpec` pins.
  */
class DockedPanelWidthFollowsSplitSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val NarrowWindowEditorFloor = 20

  private val paneId    = PaneId(0)
  private val bufferId  = BufferId(1)
  private val surfaceId = PanelId.MarkdownPreview.surfaceId
  private val font      = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val document  = (1 to 10).map(n => s"line $n").mkString("\n")

  private def atSize(
    viewport: ViewportSize,
    size: Int,
    capabilities: FrontendCapabilities = FrontendCapabilities.tui()
  ): AppState =
    val initial = AppState.initial(AppConfig.conventional)
    val state = initial.copy(
      runtime = initial.runtime.copy(viewportSize = Some(viewport), capabilities = capabilities),
      persisted = initial.persisted.copy(
        buffers = Map(bufferId -> Buffer.fromString(bufferId, document)),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId)
      )
    )
    DockedPanelFixtures.dock(
      state,
      surfaceId,
      SurfaceContent.MarkdownPreview(bufferId, "notes.md"),
      PanelPosition.Right,
      size
    )

  private def atRatio(
    viewport: ViewportSize,
    ratio: Double,
    capabilities: FrontendCapabilities = FrontendCapabilities.tui()
  ): AppState =
    val state = atSize(viewport, viewport.width / 4, capabilities)
    val tree  = state.persisted.layout.workspaceTree.flatMap(_.resizeSurface(surfaceId, ratio))
    state.copy(persisted = state.persisted.copy(layout = state.persisted.layout.copy(workspaceTree = tree)))

  private def layoutOf(state: AppState): CalculatedLayout =
    LayoutEngine.calculateLayout(state, state.runtime.viewportSize.getOrElse(fail("no viewport")))

  private def dockWidth(state: AppState): Int =
    layoutOf(state).pinnedSurfaceRects.get(surfaceId).map(_.width).getOrElse(fail("preview is not docked"))

  private def editorWidth(state: AppState): Int = layoutOf(state).editorPanelRect.width

  private def editorMinimum(state: AppState): Int =
    PaneTextArea.minimumWidth(
      state,
      paneId,
      state.persisted.config.surfaceConfig.textAreaInsets.normalized,
      state.persisted.config.editorConfig.minimumPaneWidth
    )

  private def render(state: AppState): TerminalEmulator =
    val viewport = state.runtime.viewportSize.getOrElse(fail("no viewport"))
    val writer   = new StringWriter()
    val surface  = new TerminalRenderSurface(viewport.width, viewport.height, writer, CellMetrics.cellUnit)
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      viewport,
      AwtFonts.spec(font),
      AwtFonts.spec(font),
      CellMetrics.cellUnit,
      None,
      TestMeasure.renderCaches()
    )
    surface.flush()
    TerminalEmulator.blank(viewport.width, viewport.height).consume(writer.toString)

  /** The rendered frame's width on the dock's top row: from its top-left corner to its top-right corner. */
  private def frameWidth(state: AppState): Int =
    val rect   = layoutOf(state).pinnedSurfaceRects.getOrElse(surfaceId, fail("preview is not docked"))
    val screen = render(state)
    val top    = screen.rowText(rect.y)
    val left   = top.indexOf('╭', rect.x)
    val right  = top.lastIndexOf('╮')
    withClue(screen.render)(left should be >= rect.x)
    right - left + 1

  private val narrow = ViewportSize(70, 20)

  "A docked panel in a 70-cell terminal" should "take the width its split ratio asks for" in {
    narrow.width should be < 2 * editorMinimum(atRatio(narrow, 0.2))
    List(0.2, 0.5).foreach { ratio =>
      withClue(s"ratio $ratio: ")(dockWidth(atRatio(narrow, ratio)).toDouble shouldBe (ratio * narrow.width +- 1.0))
    }
  }

  it should "grow with the ratio until the editor is at its floor" in {
    val widths = List(0.2, 0.5, 0.8).map(ratio => dockWidth(atRatio(narrow, ratio)))
    withClue(s"dock widths $widths: ")(widths shouldBe widths.distinct.sorted)
  }

  it should "leave the editor exactly the floor however much more the dock asks for" in
    List(0.8, WorkspaceTree.MaximumSplitRatio).foreach { ratio =>
      withClue(s"ratio $ratio: ")(editorWidth(atRatio(narrow, ratio)) shouldBe NarrowWindowEditorFloor)
    }

  it should "draw its frame across the whole width it is given" in
    List(0.2, 0.5, WorkspaceTree.MaximumSplitRatio).foreach { ratio =>
      val state = atRatio(narrow, ratio)
      withClue(s"ratio $ratio: ")(frameWidth(state) shouldBe dockWidth(state))
    }

  "A docked panel in a window between one and two editor minimums wide" should
    "stop where the editor keeps what it leaves the dock" in {
      val middle = ViewportSize(100, 30)
      val state  = atRatio(middle, WorkspaceTree.MaximumSplitRatio)
      val own    = editorMinimum(state)
      middle.width should (be > own and be < 2 * own)
      editorWidth(state) shouldBe middle.width - own
      dockWidth(state) shouldBe own
    }

  "A docked panel in a window at least two editor minimums wide" should "leave the editor its full minimum" in {
    val wide  = ViewportSize(160, 40)
    val state = atSize(wide, 150)
    wide.width should be >= 2 * editorMinimum(state)
    editorWidth(state) shouldBe editorMinimum(state)
  }

  it should "keep the editor its full minimum between docks on both sides" in {
    val wide    = ViewportSize(120, 40)
    val outline = SurfaceId("left-outline")
    val state =
      DockedPanelFixtures.dock(atSize(wide, 1000), outline, SurfaceContent.Outline(Nil), PanelPosition.Left, 1000)
    wide.width should be >= 2 * editorMinimum(state)
    editorWidth(state) shouldBe editorMinimum(state)
  }

  "A docked panel in a narrow GUI window" should "leave the editor its full minimum, as before" in {
    val state = atRatio(narrow, WorkspaceTree.MaximumSplitRatio, FrontendCapabilities.gui)
    narrow.width should be < 2 * editorMinimum(state)
    editorWidth(state) shouldBe editorMinimum(state)
  }
