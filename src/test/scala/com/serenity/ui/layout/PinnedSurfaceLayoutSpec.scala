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

  private val first = SurfaceId("pinned-1")

  "A pinned surface" should "sit at its offset from the text area's origin" in {
    val near = rects(List(pinned(1, 3, 2)))(first)
    val far  = rects(List(pinned(1, 5, 4)))(first)

    (far.x - near.x, far.y - near.y) shouldBe (2, 2)
  }

  it should "stay put whatever the cursor does" in {
    val here  = rects(List(pinned(1, 3, 2, Some(CursorPosition(0, 0)))))(first)
    val there = rects(List(pinned(1, 3, 2, Some(CursorPosition(9, 40)))))(first)

    there shouldBe here
  }

  it should "be pulled back inside the text area when its offset lies beyond it" in {
    val within  = LayoutEngine.calculateLayout(AppState.initial, viewport).editorPanelRect
    val clamped = rects(List(pinned(1, 10000, 10000)))(first)

    within.containsRect(clamped) shouldBe true
  }

  it should "never cover another pinned surface" in {
    val placed = rects(List(pinned(1, 3, 2), pinned(2, 3, 2)))
    val a      = placed(first)
    val b      = placed(SurfaceId("pinned-2"))

    val overlap = a.x < b.right && b.x < a.right && a.y < b.bottom && b.y < a.bottom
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
