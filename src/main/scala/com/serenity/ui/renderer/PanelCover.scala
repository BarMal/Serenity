package com.serenity.ui.renderer

import scala.annotation.tailrec

import cats.syntax.semigroup.catsSyntaxSemigroup
import com.serenity.state.models.{AppState, Damage, SurfaceId, UiSurface}
import com.serenity.ui.layout.PixelRect

/** Where each panel stood when these pixels were last painted, and what of that it hides again in this frame. A row it
  * goes on hiding can be kept, though its band holds the panel's pixels: the panel is painted over them, and the row is
  * repainted once the panel leaves it.
  */
final private[renderer] class PanelCover(
    before: Map[SurfaceId, PixelRect],
    painted: Map[SurfaceId, PixelRect],
    hidden: SurfaceId => Option[PixelRect],
    bleed: PixelRect => PixelRect
):

  /** The rows of `rowRects` that a panel covered before and does not hide now, in the row or in the pixels beside it
    * that are kept with it. The panel is one `damage` names, or one that has moved since: a change to the text moves a
    * panel the caret places, and names only the text. A panel not painted in the last frame has uncovered nothing.
    */
  def uncoveredRows(damage: Damage, rowRects: IndexedSeq[PixelRect]): Set[Int] =
    val uncovered =
      for
        id    <- (Damage.surfaceIds(damage) ++ moved).toList
        stood <- before.get(id).toList
        piece <- hidden(id).fold(List(stood))(PreservedPixels.outside(stood, _))
      yield piece
    if uncovered.isEmpty then Set.empty
    else rowRects.indices.filter(row => uncovered.exists(bleed(rowRects(row)).intersects)).toSet

  private def moved: Set[SurfaceId] =
    before.collect { case (id, stood) if painted.get(id).exists(_ != stood) => id }.toSet

  /** `damage`, naming too each panel painted again because a row it makes dirty (`dirtyBands`) lies under it. What that
    * panel does not hide is then repainted with it: its corners would otherwise be composited a second time over what
    * they were composited with before.
    */
  @tailrec
  def withPanelsOver(damage: Damage)(dirtyBands: Damage => List[PixelRect]): Damage =
    val candidates = if Damage.isEverything(damage) then Map.empty else painted -- Damage.surfaceIds(damage)
    val bands      = if candidates.isEmpty then Nil else dirtyBands(damage).map(bleed)
    val over       = candidates.collect { case (id, rect) if bands.exists(_.intersects(rect)) => Damage.Surface(id) }
    if over.isEmpty then damage else withPanelsOver(over.foldLeft(damage)(_ |+| _))(dirtyBands)

private[renderer] object PanelCover:

  /** For the rows to publish: the pixels a panel uncovers are published as the panel's own. */
  val none: PanelCover = PanelCover(Map.empty, Map.empty, _ => None, identity)

  private val quietLines: Set[SurfaceId] =
    Set(UiSurface.StatusLineSurfaceId, UiSurface.TabBarSurfaceId, UiSurface.MenuBarSurfaceId)

  def of(
    state: AppState,
    context: RenderContext,
    persistenceKey: SurfaceContentIdentity,
    panels: FramePanels
  ): PanelCover =
    PanelCover(
      context.caches.frameState.previousFloatingSurfaceRectsFor(persistenceKey),
      (panels.sites -- quietLines).view.mapValues(_.painted).toMap,
      id => panels.sites.get(id).flatMap(hiddenBy(_, state, context)),
      RendererChromePlan.withBleed(context)
    )

  /** The pixels `site`'s panel paints opaquely, however they stood before. Its rounded corners are not among them:
    * their antialiased edge is composited with what is under it, so that has to be painted afresh. Nor is anything
    * under a panel that lets the page through, or one whose edges do not fall on device pixels. The status line, tab
    * strip and menu bar are left out: they have colours of their own and cover no text to spare.
    */
  private def hiddenBy(site: PanelSite, state: AppState, context: RenderContext): Option[PixelRect] =
    val surface      = context.surface
    val wholePixels  = surface.devicePixelScaleX.isWhole && surface.devicePixelScaleY.isWhole
    val opaqueColour = state.persisted.theme.panel.background.alpha == 255
    val cornerPx     = state.persisted.config.scaledUiCornerRadiusPx
    val betweenCorners =
      site.painted.copy(yPx = site.painted.yPx + cornerPx, heightPx = site.painted.heightPx - 2 * cornerPx)
    Option.when(
      wholePixels && opaqueColour && !quietLines(site.id) && standsStillAndOpaque(site) && betweenCorners.heightPx > 0
    )(betweenCorners)

  private def standsStillAndOpaque(site: PanelSite): Boolean =
    site.content match
      case overlay: TextOverlayView =>
        overlay.alphaMultiplier == 1.0f && overlay.noticeLevel.isEmpty && overlay.verticalOffsetRows == 0.0
      case _ => false
