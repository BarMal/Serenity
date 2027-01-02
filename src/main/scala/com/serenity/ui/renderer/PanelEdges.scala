package com.serenity.ui.renderer

import com.serenity.state.models.{AppState, SurfaceId, UiSurface}
import com.serenity.ui.layout.{CornerRounding, PixelRect}

/** How a panel is painted again without its edges: what of it is `filled`, and the part its content is kept `inside`.
  */
final private[renderer] case class KeptEdges(filled: List[PixelRect], inside: PixelRect)

/** The pixels of a panel that are composited with what is under it: its rounded corners' antialiased arcs, and where a
  * device pixel is not a whole number of logical ones, its edges. Composited twice over the same page they are not what
  * a frame drawn from nothing shows. A panel painted again just where it stands, over a page that stays as it is, has
  * them right already, so they can be left alone.
  */
private[renderer] object PanelEdges:

  private val quietLines: Set[SurfaceId] =
    Set(UiSurface.StatusLineSurfaceId, UiSurface.TabBarSurfaceId, UiSurface.MenuBarSurfaceId)

  /** The panels that stand as the pixels `key` names already show them, whatever has changed inside them, clear of the
    * `chrome` and of each other.
    */
  def steady(
    state: AppState,
    context: RenderContext,
    key: SurfaceContentIdentity,
    panels: FramePanels,
    chrome: List[PixelRect]
  ): Set[SurfaceId] =
    if !PreservedPixels.clipsKeptPixels(context.surface) then Set.empty
    else
      val painted  = context.caches.frameState.paintedPanels.of(context.surface)
      val floating = context.caches.frameState.previousFloatingSurfaceRectsFor(key)
      def alone(site: PanelSite): Boolean =
        !panels.sites.valuesIterator.exists(other => other.id != site.id && other.painted.intersects(site.painted)) &&
          !floating.exists((id, rect) => id != site.id && rect.intersects(site.painted)) &&
          !chrome.exists(_.intersects(site.painted))
      panels.sites.collect {
        case (id, site)
            if hidesThePage(site, state) && painted.get(id -> key).exists(standsAs(_, site, context)) && alone(site) =>
          id
      }.toSet

  /** How each of `steady` is painted again without its edges. */
  def keptBy(
    steady: Set[SurfaceId],
    panels: FramePanels,
    state: AppState,
    context: RenderContext
  ): Map[SurfaceId, KeptEdges] =
    steady.flatMap(id => panels.sites.get(id).map(site => id -> of(site.painted, state, context))).toMap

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
        ) && was.borderCells == is.borderCells &&
        was.framePx(context.cellMetrics) == is.framePx(context.cellMetrics) &&
        was.alphaMultiplier == is.alphaMultiplier && was.noticeLevel == is.noticeLevel
      case _ => false

  /** Of a corner only the pixels outside its arc and those its outline is drawn in, and one more as a curve's smoothing
    * can reach it: what is inside is the panel's own and can change. Where a device pixel is not a whole number of
    * logical ones an edge can fall inside one, and what is kept of it then reaches a logical pixel either side,
    * whichever way the clip rounds.
    */
  private def of(panel: PixelRect, state: AppState, context: RenderContext): KeptEdges =
    val radius =
      CornerRounding.effectiveRadiusPx(state.persisted.config.scaledUiCornerRadiusPx, panel.widthPx, panel.heightPx)
    val wholePixels = context.surface.devicePixelScaleX.isWhole && context.surface.devicePixelScaleY.isWhole
    val reachPx     = if wholePixels then 0 else 1
    val thickness   = state.persisted.config.scaledUiOutlineThicknessPx.toDouble
    val outlinePx   = math.ceil(thickness / 2) + thickness / 2
    val corners = arcSteps(radius, insideRadius = radius - outlinePx - 1).flatMap { step =>
      val width = step.widthPx + 2 * reachPx
      for
        y <- List(panel.yPx + step.fromPx - reachPx, panel.bottomPx - step.untilPx - reachPx)
        x <- List(panel.xPx - reachPx, panel.rightPx - step.widthPx - reachPx)
      yield PixelRect(x, y, width, step.untilPx - step.fromPx + 2 * reachPx)
    }
    val insetPx = math.ceil(outlinePx).toInt + reachPx
    val inside =
      PixelRect(
        panel.xPx + insetPx,
        panel.yPx + insetPx,
        panel.widthPx - 2 * insetPx,
        panel.heightPx - 2 * insetPx
      )
    KeptEdges(PixelRect.uncoveredWithin(panel, corners ++ PreservedPixels.outside(panel, inside)), inside)

  /** Rows `fromPx` until `untilPx` of a corner, counted from the panel's top or bottom, and how far in from its side
    * the arc reaches in them.
    */
  final private case class ArcStep(fromPx: Int, untilPx: Int, widthPx: Int)

  /** The rows of a corner of `radius`, each as far in as anything in it is `insideRadius` or more from its centre. */
  private def arcSteps(radius: Int, insideRadius: Double): List[ArcStep] =
    (0 until radius).toList
      .map { row =>
        val up      = (radius - row).toDouble
        val between = math.sqrt((insideRadius * insideRadius - up * up).max(0.0))
        ArcStep(row, row + 1, math.ceil(radius - between).toInt)
      }
      .foldLeft(List.empty[ArcStep]) {
        case (last :: rest, next) if last.widthPx == next.widthPx => last.copy(untilPx = next.untilPx) :: rest
        case (steps, next)                                        => next :: steps
      }
