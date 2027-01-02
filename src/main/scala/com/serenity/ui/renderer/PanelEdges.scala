package com.serenity.ui.renderer

import com.serenity.state.models.{AppState, SurfaceId, UiSurface}
import com.serenity.ui.layout.PixelRect

/** The pixels of a panel that are composited with what is under it: its rounded corners' antialiased arcs, and where a
  * device pixel is not a whole number of logical ones, its edges. Composited twice over the same page they are not what
  * a frame drawn from nothing shows. A panel painted again just where it stands has them right already, so they can be
  * left alone wherever the frame keeps the page under them.
  */
private[renderer] object PanelEdges:

  private val quietLines: Set[SurfaceId] =
    Set(UiSurface.StatusLineSurfaceId, UiSurface.TabBarSurfaceId, UiSurface.MenuBarSurfaceId)

  /** The panels that stand as the pixels `key` names already show them, whatever has changed inside them, and the edges
    * of each.
    */
  def steady(
    state: AppState,
    context: RenderContext,
    key: SurfaceContentIdentity,
    panels: FramePanels
  ): Map[SurfaceId, List[PixelRect]] =
    if !PreservedPixels.clipsKeptPixels(context.surface) then Map.empty
    else
      val painted  = context.caches.frameState.paintedPanels.of(context.surface)
      val floating = context.caches.frameState.previousFloatingSurfaceRectsFor(key)
      def alone(site: PanelSite): Boolean =
        !panels.sites.valuesIterator.exists(other => other.id != site.id && other.painted.intersects(site.painted)) &&
          !floating.exists((id, rect) => id != site.id && rect.intersects(site.painted))
      panels.sites.collect {
        case (id, site)
            if hidesThePage(site, state) && painted.get(id -> key).exists(standsAs(_, site, context)) && alone(site) =>
          id -> of(site.painted, state, context)
      }

  /** What of `edges` lies in `kept`, the pixels a frame does not paint the page over. */
  def within(edges: Map[SurfaceId, List[PixelRect]], kept: List[PixelRect]): Map[SurfaceId, List[PixelRect]] =
    if edges.isEmpty then edges
    else
      val bands = PreservedPixels.joinedRows(kept)
      edges.view.mapValues(pieces => bands.flatMap(band => pieces.flatMap(_.intersection(band)))).toMap

  /** Whether `site`'s panel lets nothing through but at its edges. The status line, tab strip and menu bar are left
    * out: they have colours of their own and cover no text to spare.
    */
  def hidesThePage(site: PanelSite, state: AppState): Boolean =
    val opaque = site.content match
      case overlay: TextOverlayView =>
        overlay.alphaMultiplier == 1.0f && overlay.noticeLevel.isEmpty && overlay.verticalOffsetRows == 0.0
      case _ => false
    opaque && state.persisted.theme.panel.background.alpha == 255 && !quietLines(site.id)

  private def standsAs(before: PaintedPanel, site: PanelSite, context: RenderContext): Boolean =
    (before.content, site.content) match
      case (was: TextOverlayView, is: TextOverlayView) =>
        before.matches(
          context.surface.viewportWidth,
          context.surface.viewportHeight,
          before.cursorVisible,
          site.rect,
          site.bounds
        ) && was.borderCells == is.borderCells && was.framePx(context.cellMetrics) == is.framePx(context.cellMetrics) &&
        was.alphaMultiplier == is.alphaMultiplier && was.noticeLevel == is.noticeLevel
      case _ => false

  /** Where a device pixel is not a whole number of logical ones an edge can fall inside one, and what is kept of it
    * then reaches a logical pixel either side, whichever way the clip rounds.
    */
  private def of(panel: PixelRect, state: AppState, context: RenderContext): List[PixelRect] =
    val radius           = state.persisted.config.scaledUiCornerRadiusPx.min(panel.widthPx / 2).min(panel.heightPx / 2)
    val wholePixels      = context.surface.devicePixelScaleX.isWhole && context.surface.devicePixelScaleY.isWhole
    val reachPx          = if wholePixels then 0 else 1
    val (left, top)      = (panel.xPx - reachPx, panel.yPx - reachPx)
    val (corner, edge)   = (radius + reachPx, 2 * reachPx)
    val (acrossX, downY) = (panel.xPx + radius, panel.yPx + radius)
    val (rightX, lowY)   = (panel.rightPx - radius, panel.bottomPx - radius)
    List(
      PixelRect(left, top, corner, corner),
      PixelRect(rightX, top, corner, corner),
      PixelRect(left, lowY, corner, corner),
      PixelRect(rightX, lowY, corner, corner),
      PixelRect(acrossX, top, rightX - acrossX, edge),
      PixelRect(acrossX, panel.bottomPx - reachPx, rightX - acrossX, edge),
      PixelRect(left, downY, edge, lowY - downY),
      PixelRect(panel.rightPx - reachPx, downY, edge, lowY - downY)
    ).filter(piece => piece.widthPx > 0 && piece.heightPx > 0)
