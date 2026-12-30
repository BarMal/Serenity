package com.serenity.ui.renderer

import com.serenity.config.DockedCornerStyle
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.{AboveCursorStackFixtures, DockedPanelFixtures, MockRenderSurface, TestWorkspaceTrees}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Dedicated unit coverage for `RendererFloatingPanels` (issue #1421).
  *
  * The backdrop-dimming half of [[RendererFloatingPanels.renderModalLayer]] already has direct coverage in
  * `FileWorkflowModalRenderingSpec` ("dim the workspace behind a blocking modal..."), and every modal/floating
  * overlay's *content* is exercised end-to-end by the many `*ModalRenderingSpec`/`*OverlaySpec` specs -- this spec
  * targets the two things about this object those specs pass through without pinning: the trivial
  * `pinnedAndExpandedSurfaces` delegation, blur being skipped behind a docked panel even when the surface material
  * calls for it (its slot holds only cleared background), and floating panels having their *exact* on-screen pixel rect
  * remembered on `RendererFrameState` (the fact [[RendererFrameState.previousFloatingSurfaceRects]] itself round-trips
  * a map is already covered by `RendererFrameStateSpec`; what is not covered anywhere else is that
  * `RendererFloatingPanels` computes and hands it the *right* rect for a real floating overlay).
  */
class RendererFloatingPanelsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private def baseState(): AppState =
    val buffer = Buffer.fromString(bufferId, "alpha\nbeta\ngamma")
    val pane   = EditorPane.withBuffer(paneId, bufferId)

    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId)
      )
    )

  "pinnedAndExpandedSurfaces" should "return exactly state.pinnedSurfaces, including a currently-expanded one" in {
    val surfaceId = SurfaceId("diagnostics")
    val docked =
      DockedPanelFixtures.dock(baseState(), surfaceId, SurfaceContent.Diagnostics(Nil), PanelPosition.Right, 22)
    val expanded = DockedPanelFixtures.expand(docked, surfaceId)

    RendererFloatingPanels.pinnedAndExpandedSurfaces(expanded) shouldBe expanded.pinnedSurfaces
    RendererFloatingPanels.pinnedAndExpandedSurfaces(expanded).map(_.id) shouldBe List(surfaceId)
  }

  it should "return an empty list when nothing is docked" in {
    RendererFloatingPanels.pinnedAndExpandedSurfaces(baseState()) shouldBe Nil
  }

  "renderFloatingPanels" should "remember the exact on-screen pixel rect it painted a floating overlay's surface at" in {
    val surfaceId = SurfaceId("peek")
    val state = baseState().copy(
      persisted = baseState().persisted.copy(focus = Focus.Surface(surfaceId)),
      runtime = baseState().runtime.copy(
        uiSurfaces = List(
          UiSurface(
            surfaceId,
            SurfaceContent.QuickInfo("signature(value: Int)"),
            SurfacePresentation.Floating(Some(CursorPosition(0, 2)), SurfacePlacement.AboveCursor)
          )
        )
      )
    )
    val surface      = new MockRenderSurface(100, 30, persistentContent = true)
    val viewportSize = ViewportSize(100, 30)

    val caches = com.serenity.testkit.TestMeasure.renderCaches()
    RendererEntryPoints.render(state, cursorVisible = false, surface, viewportSize, caches)

    val layout  = LayoutEngine.calculateLayout(state, viewportSize)
    val overlay = layout.aboveCursorOverlayRect.getOrElse(fail("expected an above-cursor overlay rect"))
    // Mirrors the (defaultFont, cellMetrics) `RendererEntryPoints.render`'s no-font overload resolves to internally.
    val cellMetrics = TestMeasure.cellMetrics(TestFontSpecs.logical("Monospaced", 12))
    val leftPx      = cellMetrics.toPixelX(overlay.x)
    val topPx       = cellMetrics.toPixelY(overlay.y)
    val expectedRect = PixelRect(
      leftPx,
      topPx,
      cellMetrics.toPixelX(overlay.right) - leftPx,
      cellMetrics.toPixelY(overlay.bottom) - topPx
    )

    val key = SurfaceContentIdentity(surface)
    caches.frameState.previousFloatingSurfaceRectsFor(key) shouldBe Map(surfaceId -> expectedRect)
  }

  it should "paint every surface stacked above the cursor, not just one of them" in {
    val state   = AboveCursorStackFixtures.lensAndPeek(20)
    val surface = new MockRenderSurface(100, 30, persistentContent = true)
    val caches  = com.serenity.testkit.TestMeasure.renderCaches()

    RendererEntryPoints.render(state, cursorVisible = false, surface, AboveCursorStackFixtures.StackViewport, caches)

    caches.frameState.previousFloatingSurfaceRectsFor(SurfaceContentIdentity(surface)).keySet shouldBe
      Set(AboveCursorStackFixtures.lensId(state), AboveCursorStackFixtures.peekId(state))
  }

  it should "set a version preview's text inside its frame, from the line it starts at" in {
    val surfaceId = SurfaceId("version-preview")
    val version   = Buffer.fromString(BufferId(-1), "skipped line\nZanzibar opens the chapter")
    val state = baseState().copy(runtime =
      baseState().runtime.copy(uiSurfaces =
        List(
          UiSurface(
            surfaceId,
            SurfaceContent.VersionPreview("chapter.txt", version, firstLine = 1),
            SurfacePresentation.Floating(None, SurfacePlacement.Corner(com.serenity.config.CornerPosition.TopRight))
          )
        )
      )
    )
    val surface = new MockRenderSurface(100, 30, persistentContent = true)
    val caches  = com.serenity.testkit.TestMeasure.renderCaches()

    RendererEntryPoints.render(state, cursorVisible = false, surface, ViewportSize(100, 30), caches)

    val drawn = surface.putStringCalls.map(_.s) ++ surface.drawRunPxCalls.map(_.s)
    drawn.exists(_.contains("Zanzibar")) shouldBe true
    drawn.exists(_.contains("skipped line")) shouldBe false
    caches.frameState.previousFloatingSurfaceRectsFor(SurfaceContentIdentity(surface)).keySet should contain(surfaceId)
  }

  "renderPinnedPanels" should "not clip a docked panel to a sub-rect" in {
    val surfaceId = SurfaceId("diagnostics")
    val state = DockedPanelFixtures.dock(
      baseState(),
      surfaceId,
      SurfaceContent.Diagnostics(Nil),
      PanelPosition.Right,
      22
    )
    // Square corners: a rounded panel is clipped to its shape, which the mock surface records as a rect clip.
    val squared = state.copy(persisted =
      state.persisted.copy(config =
        state.persisted.config.withUiCornerRadiusPx(0).withDockedCornerStyle(DockedCornerStyle.Flush)
      )
    )
    val surface = new MockRenderSurface(100, 30)

    RendererEntryPoints.render(
      squared,
      cursorVisible = true,
      surface,
      ViewportSize(100, 30),
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.rectClipCalls shouldBe empty
  }

  "renderFloatingPanels" should "forget a floating surface's remembered rect once it stops being painted" in {
    val surfaceId = SurfaceId("peek")
    val withPeek = baseState().copy(
      persisted = baseState().persisted.copy(focus = Focus.Surface(surfaceId)),
      runtime = baseState().runtime.copy(
        uiSurfaces = List(
          UiSurface(
            surfaceId,
            SurfaceContent.QuickInfo("x"),
            SurfacePresentation.Floating(Some(CursorPosition(0, 2)), SurfacePlacement.AboveCursor)
          )
        )
      )
    )
    val withoutPeek  = baseState()
    val surface      = new MockRenderSurface(100, 30, persistentContent = true)
    val viewportSize = ViewportSize(100, 30)
    val caches       = com.serenity.testkit.TestMeasure.renderCaches()

    RendererEntryPoints.render(withPeek, cursorVisible = false, surface, viewportSize, caches)
    RendererEntryPoints.render(withoutPeek, cursorVisible = false, surface, viewportSize, caches)

    val key = SurfaceContentIdentity(surface)
    caches.frameState.previousFloatingSurfaceRectsFor(key) shouldBe Map.empty
  }
