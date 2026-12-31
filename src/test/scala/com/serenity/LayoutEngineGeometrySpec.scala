package com.serenity

import com.serenity.command.{CommandRegistry, CommandRunner}
import com.serenity.config.{AppConfig, DockedCornerStyle, InterfaceDensity, StatusLinePlacement, TextAreaInsets}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.ActivePane
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LayoutEngineGeometrySpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(120, 36)

  private def viewportRect: LayoutRect =
    LayoutRect(0, 0, viewport.width, viewport.height)

  private def contentAreaFor(layout: CalculatedLayout): LayoutRect =
    layout.gutterRect match
      case Some(gutter) => LayoutRect(0, 0, viewport.width, gutter.y)
      case None         => viewportRect

  private def assertInside(owner: LayoutRect, child: LayoutRect, clue: String): Unit =
    withClue(clue) {
      owner.containsRect(child) shouldBe true
    }

  "LayoutRect" should "define explicit containment semantics for cell-space rectangles" in {
    val outer = LayoutRect(2, 3, 10, 5)

    outer.contains(2, 3) shouldBe true
    outer.contains(11, 7) shouldBe true
    outer.contains(12, 7) shouldBe false
    outer.contains(11, 8) shouldBe false
    outer.containsRect(LayoutRect(4, 4, 2, 2)) shouldBe true
    outer.containsRect(LayoutRect(4, 4, 9, 2)) shouldBe false
  }

  it should "keep editor, panel, line-number, and gutter rectangles within their owned viewport regions" in
    List(InterfaceDensity.Compact, InterfaceDensity.Comfortable, InterfaceDensity.Spacious).foreach { density =>
      val configuredState = AppState.initial.copy(
        persisted = AppState.initial.persisted.copy(
          config = AppConfig.default
            .withDockedCornerStyle(DockedCornerStyle.Flush)
            .withInterfaceDensity(density)
            .withLineNumbers(true)
            .withStatusLinePlacement(StatusLinePlacement.Pinned)
            .withTextAreaInsets(TextAreaInsets.percent(left = 0.05, right = 0.10))
            .withUiElementGap(Some(2))
        )
      )
      val state = DockedPanelFixtures.dockAllContent(
        configuredState,
        List(
          (SurfaceId("left-panel"), SurfaceContent.Outline(Nil), PanelPosition.Left, 14),
          (SurfaceId("right-panel"), SurfaceContent.Diagnostics(Nil), PanelPosition.Right, 18),
          (SurfaceId("top-panel"), SurfaceContent.Terminal("Build", 0), PanelPosition.Top, 4),
          (SurfaceId("bottom-panel"), SurfaceContent.Diagnostics(Nil), PanelPosition.Bottom, 5)
        )
      )
      val layout          = LayoutEngine.calculateLayout(state, viewport)
      val workspaceLayout = LayoutEngine.calculateEditorWorkspaceLayout(state, layout)
      val contentArea     = contentAreaFor(layout)

      layout.gutterRect.foreach { gutter =>
        withClue(s"density=$density gutter") {
          gutter.x shouldBe 0
          gutter.width shouldBe viewport.width
          gutter.bottom shouldBe viewport.height
        }
      }

      val activeLayout = ActivePane.of(state, layout)
      List(
        "editor panel" -> layout.editorPanelRect,
        "left spacer"  -> activeLayout.leftSpacerRect,
        "right spacer" -> activeLayout.rightSpacerRect
      ).foreach {
        case (name, rect) =>
          assertInside(contentArea, rect, s"density=$density $name")
      }

      activeLayout.lineNumberRect.foreach(rect => assertInside(contentArea, rect, s"density=$density line numbers"))
      layout.pinnedPanelRects.foreach {
        case (position, rect) =>
          assertInside(contentArea, rect, s"density=$density pinned panel $position")
      }
      layout.pinnedSurfaceRects.foreach {
        case (surfaceId, rect) =>
          assertInside(contentArea, rect, s"density=$density pinned surface $surfaceId")
      }

      val activePane = workspaceLayout.activePaneLayout(state).getOrElse(fail("expected active pane layout"))
      assertInside(layout.editorPanelRect, activePane.paneRect, s"density=$density active pane")
      assertInside(activePane.paneRect, activePane.contentRect, s"density=$density active content")
      assertInside(contentArea, activePane.headerRect, s"density=$density active header")
      activePane.headerRect.bottom shouldBe activePane.contentRect.y
      layout.gutterRect.foreach(gutter => activePane.contentRect.bottom should be <= gutter.y)
    }

  it should "keep below-cursor overlays inside the active editor content rectangle" in {
    val buffer = Buffer
      .fromString(BufferId(1), "alpha\nbeta\ngamma\ndelta")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val runner = CommandRunner.empty.activate(CommandRegistry.default, AppConfig.default)
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = AppState.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0))
        ),
        focus = Focus.Surface(SurfaceId("command-runner"))
      ),
      runtime = AppState.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout       = LayoutEngine.calculateLayout(state, viewport)
    val contentRect  = LayoutEngine.calculateEditorWorkspaceLayout(state, layout).activeContentRect(state).get
    val overlayRects = layout.belowCursorOverlayStack.map(_._2)

    overlayRects should not be empty
    overlayRects.foreach(rect => assertInside(contentRect, rect, s"overlay $rect"))
  }

  it should "keep above-cursor overlays inside the active editor content rectangle" in {
    val buffer = Buffer
      .fromString(BufferId(1), "alpha\nbeta\ngamma\ndelta")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = AppState.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0))
        ),
        focus = Focus.Surface(SurfaceId("quick-info"))
      ),
      runtime = AppState.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("quick-info"),
            SurfaceContent.QuickInfo("List.map(f)"),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.AboveCursor)
          )
        )
      )
    )
    val layout      = LayoutEngine.calculateLayout(state, viewport)
    val contentRect = LayoutEngine.calculateEditorWorkspaceLayout(state, layout).activeContentRect(state).get
    val overlayRect = layout.aboveCursorOverlayRect.getOrElse(fail("expected above-cursor overlay"))

    assertInside(contentRect, overlayRect, s"above-cursor overlay $overlayRect")
  }

  // issue #1059: a settings group drilled into from either entry point renders on the one command-runner surface
  // now, so there is no second below-cursor surface to stack alongside it -- this now just confirms the one surface
  // still stays clamped inside a tiny active editor content rectangle.
  it should "keep the below-cursor command surface inside tiny active editor content rectangles" in {
    val tinyViewport = ViewportSize(32, 6)
    val cursor       = CursorPosition(1, 2)
    val buffer = Buffer
      .fromString(BufferId(1), "alpha\nbeta\ngamma\ndelta")
      .copy(editing = EditingState(List(cursor)))
    given CommandRegistry = CommandRegistry.default
    val runner = CommandRunner.empty
      .activate(CommandRegistry.default, AppConfig.default)
      .openSettings
      .enterSelectedGroup
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        config = AppConfig.default
          .withLineNumbers(false)
          .withoutStatusLine
          .withTextAreaInsets(TextAreaInsets()),
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = AppState.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0))
        ),
        focus = Focus.Surface(SurfaceId("command-runner"))
      ),
      runtime = AppState.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout      = LayoutEngine.calculateLayout(state, tinyViewport)
    val contentRect = LayoutEngine.calculateEditorWorkspaceLayout(state, layout).activeContentRect(state).get
    val stack       = layout.belowCursorOverlayStack

    stack.map(_._1) shouldBe List(SurfaceId("command-runner"))
    stack.foreach { case (surfaceId, rect) => assertInside(contentRect, rect, s"$surfaceId") }
  }

  it should "reserve configured gaps before clamping oversized pinned side panels" in {
    val constrainedViewport = ViewportSize(20, 8)
    val gap                 = 2
    val configuredState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        config = AppConfig.default
          .withLineNumbers(false)
          .withoutStatusLine
          .withTextAreaInsets(TextAreaInsets.percent(left = 0.0, right = 0.0))
          .withUiElementGap(Some(gap.toDouble))
      )
    )
    val state = DockedPanelFixtures.dockAllContent(
      configuredState,
      List(
        (SurfaceId("left-panel"), SurfaceContent.Outline(Nil), PanelPosition.Left, 15),
        (SurfaceId("right-panel"), SurfaceContent.Diagnostics(Nil), PanelPosition.Right, 10)
      )
    )

    val layout       = LayoutEngine.calculateLayout(state, constrainedViewport)
    val viewportRect = LayoutRect(0, 0, constrainedViewport.width, constrainedViewport.height)
    val leftPanel    = layout.pinnedPanelRects(PanelPosition.Left)
    val rightPanel   = layout.pinnedPanelRects(PanelPosition.Right)

    assertInside(viewportRect, leftPanel, "left panel")
    assertInside(viewportRect, rightPanel, "right panel")
    assertInside(viewportRect, layout.editorPanelRect, "editor panel")
    leftPanel.right + gap should be <= layout.editorPanelRect.x
    layout.editorPanelRect.right + gap should be <= rightPanel.x
  }

  it should "reserve configured gaps before clamping oversized pinned top and bottom panels" in {
    val constrainedViewport = ViewportSize(18, 9)
    val gap                 = 2
    val configuredState = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        config = AppConfig.default
          .withDockedCornerStyle(DockedCornerStyle.Flush)
          .withLineNumbers(false)
          .withoutStatusLine
          .withTextAreaInsets(TextAreaInsets.percent(left = 0.0, right = 0.0, top = 0.0, bottom = 0.0))
          .withUiElementGap(Some(gap.toDouble))
      )
    )
    val state = DockedPanelFixtures.dockAllContent(
      configuredState,
      List(
        (SurfaceId("top-panel"), SurfaceContent.Terminal("Build", 0), PanelPosition.Top, 6),
        (SurfaceId("bottom-panel"), SurfaceContent.Diagnostics(Nil), PanelPosition.Bottom, 5)
      )
    )

    val layout       = LayoutEngine.calculateLayout(state, constrainedViewport)
    val viewportRect = LayoutRect(0, 0, constrainedViewport.width, constrainedViewport.height)
    val topPanel     = layout.pinnedPanelRects(PanelPosition.Top)
    val bottomPanel  = layout.pinnedPanelRects(PanelPosition.Bottom)

    assertInside(viewportRect, topPanel, "top panel")
    assertInside(viewportRect, bottomPanel, "bottom panel")
    assertInside(viewportRect, layout.editorPanelRect, "editor panel")
    topPanel.bottom + gap should be <= layout.editorPanelRect.y
    layout.editorPanelRect.bottom + gap should be <= bottomPanel.y
  }

  it should "apply horizontal spacer overrides consistently to workspace and active pane bounds" in {
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        config = AppConfig.default
          .withLineNumbers(false)
          .withoutStatusLine
          .withTextAreaInsets(TextAreaInsets())
      )
    )

    val spacerPercentage = 0.25
    val layout           = LayoutEngine.calculateLayout(state, viewport, spacerPercentage)
    val paneLayout = LayoutEngine
      .calculateEditorWorkspaceLayout(state, layout)
      .activePaneLayout(state)
      .getOrElse(fail("expected active pane layout"))

    paneLayout.leftSpacerRect.width shouldBe (viewport.width * spacerPercentage).toInt
    paneLayout.rightSpacerRect.width shouldBe (viewport.width * spacerPercentage).toInt
    paneLayout.paneRect shouldBe layout.editorPanelRect
    paneLayout.headerRect.x shouldBe paneLayout.leftSpacerRect.x
    paneLayout.headerRect.right shouldBe paneLayout.rightSpacerRect.right
    paneLayout.contentRect.x shouldBe paneLayout.leftSpacerRect.right
    paneLayout.contentRect.width shouldBe paneLayout.rightSpacerRect.x - paneLayout.leftSpacerRect.right
  }
end LayoutEngineGeometrySpec
