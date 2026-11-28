package com.serenity.ui.layout

import com.serenity.state.models.*

/** Rects for the surfaces the user has pinned over the text: each keeps its offset from the text area's origin,
  * wherever the cursor goes, is pulled back inside the area, and is moved down past a pinned surface already placed
  * there.
  */
private[layout] object PinnedSurfaceLayout:

  def calculate(state: AppState, area: LayoutRect): List[(SurfaceId, LayoutRect)] =
    val pinned = state.floatingSurfaces.reverse.collect {
      case surface @ UiSurface(_, _, SurfacePresentation.Floating(_, SurfacePlacement.Pinned(column, row)), _) =>
        (surface, column, row)
    }
    pinned
      .foldLeft(List.empty[(SurfaceId, LayoutRect)]) {
        case (placed, (surface, column, row)) =>
          val width  = math.min(area.width, FloatingSurfaceSizing.width(surface.content, state, area))
          val height = math.min(area.height, FloatingSurfaceSizing.height(surface.content, width, area.height, state))
          val x      = clamped(area.x + column, area.x, area.right - width)
          val y      = clamped(area.y + row, area.y, area.bottom - height)
          placed :+ (surface.id -> clearOf(LayoutRect(x, y, width, height), placed.map(_._2), area))
      }

  private def clamped(value: Int, low: Int, high: Int): Int = math.max(low, math.min(value, high))

  private def overlaps(a: LayoutRect, b: LayoutRect): Boolean =
    a.x < b.right && b.x < a.right && a.y < b.bottom && b.y < a.bottom

  private def clearOf(rect: LayoutRect, placed: List[LayoutRect], area: LayoutRect): LayoutRect =
    placed.find(overlaps(rect, _)) match
      case Some(blocker) =>
        val below = rect.copy(y = blocker.bottom)
        if below.bottom <= area.bottom then clearOf(below, placed, area)
        else rect.copy(y = clamped(blocker.y - rect.height, area.y, area.bottom - rect.height))
      case None => rect
