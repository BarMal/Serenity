package com.serenity.ui.layout

import com.serenity.rope.Balance
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A pinned surface keeps its place in the text area: it neither follows the cursor nor leaves the pane. */
class PinnedSurfaceLayoutSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(80, 24)

  private def pinned(id: Int, column: Int, row: Int, anchor: Option[CursorPosition] = None): UiSurface =
    UiSurface(
      id = SurfaceId(s"pinned-$id"),
      content = SurfaceContent.StatusLine("pinned"),
      presentation = SurfacePresentation.Floating(anchor, SurfacePlacement.Pinned(column, row))
    )

  private def rects(surfaces: List[UiSurface]): Map[SurfaceId, LayoutRect] =
    val base  = AppState.initial
    val state = base.copy(runtime = base.runtime.copy(uiSurfaces = surfaces, viewportSize = Some(viewport)))
    LayoutEngine.calculateLayout(state, viewport).cornerOverlayStack.toMap

  "A pinned surface" should "sit at its offset from the text area's origin" in {
    val near = rects(List(pinned(1, 3, 2)))(SurfaceId("pinned-1"))
    val far  = rects(List(pinned(1, 5, 4)))(SurfaceId("pinned-1"))

    (far.x - near.x, far.y - near.y) shouldBe (2, 2)
  }

  it should "stay put whatever the cursor does" in {
    val here  = rects(List(pinned(1, 3, 2, Some(CursorPosition(0, 0)))))(SurfaceId("pinned-1"))
    val there = rects(List(pinned(1, 3, 2, Some(CursorPosition(9, 40)))))(SurfaceId("pinned-1"))

    there shouldBe here
  }

  it should "be pulled back inside the text area when its offset lies beyond it" in {
    val within  = LayoutEngine.calculateLayout(AppState.initial, viewport).editorPanelRect
    val clamped = rects(List(pinned(1, 10000, 10000)))(SurfaceId("pinned-1"))

    within.containsRect(clamped) shouldBe true
  }

  it should "never cover another pinned surface" in {
    val placed = rects(List(pinned(1, 3, 2), pinned(2, 3, 2)))
    val first  = placed(SurfaceId("pinned-1"))
    val second = placed(SurfaceId("pinned-2"))

    val overlap = first.x < second.right && second.x < first.right && first.y < second.bottom && second.y < first.bottom
    overlap shouldBe false
  }

  it should "leave the cursor-anchored stacks alone" in {
    val base    = AppState.initial.copy(runtime = AppState.initial.runtime.copy(viewportSize = Some(viewport)))
    val without = LayoutEngine.calculateLayout(base, viewport)
    val withIt = LayoutEngine.calculateLayout(
      base.copy(runtime = base.runtime.copy(uiSurfaces = List(pinned(1, 3, 2)))),
      viewport
    )

    withIt.copy(cornerOverlayStack = without.cornerOverlayStack) shouldBe without
  }

end PinnedSurfaceLayoutSpec
