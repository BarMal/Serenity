package com.serenity.ui.renderer

import com.serenity.ui.layout.{LayoutRect, PixelRect}

/** Where what a pane paints inside its content is cut off, so that it stays on pixels a frame clears for it. */
private[renderer] object PaneContentClip:

  private val UnboundedPx = 1 << 20

  /** A last row that starts inside the pane but ends past it is cut off at the pane's bottom edge. Left unclipped its
    * glyphs land on the status row, which a frame that repaints chrome clears and one that does not leaves covered, so
    * the same document drew two ways depending on the frame before. Only the bottom is bounded here; the sides of what
    * a pane paints inside its content are [[withinColumns]]'s.
    *
    * `room`, what is left of the content under the last row when that is too little for another, is background a frame
    * may keep ([[RendererChromePlan.roomBelowRows]]), so the last row's ink is cut off above it too (#2634).
    */
  def aboveBottomOf(contentRect: LayoutRect, room: Option[PixelRect], context: RenderContext)(
    paint: => Unit
  ): Unit =
    (context.surface.panelOutlines, room) match
      case (Some(clipping), Some(below)) =>
        clipping.withPixelClip(0, 0, UnboundedPx, below.yPx)(paint)
      case (Some(clipping), None) if contentRect.bottom < context.surface.viewportHeight =>
        clipping.withRectClip(0, 0, context.surface.viewportWidth, contentRect.bottom)(paint)
      case _ => paint

  /** Cuts a line number off at the bottom edge of its `column`, where [[aboveBottomOf]] cuts the text beside it: a
    * frame keeps and clears the column's own pixels, so ink below them would last only until the next frame.
    * `inkBottomPx` is how far down the number can reach; one that stays inside the column is spared the clip.
    */
  def aboveBottomOfColumn(column: LayoutRect, inkBottomPx: Int, context: RenderContext)(paint: => Unit): Unit =
    val bottomPx = context.cellMetrics.toPixelY(column.bottom)
    context.surface.panelOutlines match
      case Some(clipping) if context.surface.addressesPixels && inkBottomPx > bottomPx =>
        clipping.withPixelClip(0, 0, UnboundedPx, bottomPx)(paint)
      case _ => paint

  /** Whether painting `painted` of a pane's `rows` (all of them when `None`) can put ink below the last: only a row
    * within a line of it does, as the surface takes every ink to reach no further when it keeps rows clear of it. A
    * typing frame further up is spared the clip.
    */
  def reachesBelowRows(rows: Int, painted: Option[Set[Int]]): Boolean =
    painted.forall(_.exists(_ >= rows - 2))

  /** Bounds the sides of what a pane paints inside its content (#2481). A frame that redraws only some rows keeps each
    * kept row's band, which reaches [[RendererChromePlan.BleedPx]] past the content on a side nothing abuts and not at
    * all on a side another pane abuts; ink beyond that is cleared and not redrawn, where a frame from scratch would
    * show it, and on a shared side it lands on the neighbour's pixels, which that frame paints over. So the content
    * paints no further than what is kept, on a surface that can clip between cells; one that cannot has no such margin.
    * The chrome around the content, which the insets can make wider, is not bounded.
    *
    * Nor is ink over the first row, unless a pane abuts it there (`paneAbove`): the last row of that pane, and the room
    * under it, are kept without regard to what a pane below puts on them.
    */
  def withinColumns(contentRect: LayoutRect, shared: SharedSides, paneAbove: Boolean, context: RenderContext)(
    paint: => Unit
  ): Unit =
    val surface = context.surface
    surface.panelOutlines match
      case Some(clipping) if surface.addressesPixels =>
        val metrics = context.cellMetrics
        val leftPx  = metrics.toPixelX(contentRect.x) - (if shared.left then 0 else RendererChromePlan.BleedPx)
        val rightPx = metrics.toPixelX(contentRect.right) + (if shared.right then 0 else RendererChromePlan.BleedPx)
        val topPx   = if paneAbove then metrics.toPixelY(contentRect.y) else 0
        clipping.withPixelClip(leftPx, topPx, rightPx - leftPx, UnboundedPx)(paint)
      case Some(clipping) if shared.left || shared.right =>
        val left  = if shared.left then contentRect.x else 0
        val right = if shared.right then contentRect.right else surface.viewportWidth
        clipping.withRectClip(left, 0, right - left, surface.viewportHeight)(paint)
      case _ => paint
