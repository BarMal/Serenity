package com.serenity.ui.renderer

import scala.annotation.tailrec

import cats.syntax.semigroup.catsSyntaxSemigroup
import com.serenity.state.models.{AppState, Damage, PaneId, SurfaceId, UiSurface}
import com.serenity.ui.layout.PixelRect

/** Where each panel stood when these pixels were last painted, and what of that it hides again in this frame. A row it
  * goes on hiding can be kept, though its band holds the panel's pixels: the panel is painted over them, and the row is
  * repainted once the panel leaves it.
  *
  * `steady` are the panels whose edges are not painted again ([[PanelEdges]]): such a panel hides all it stands on.
  */
final private[renderer] class PanelCover(
    before: Map[SurfaceId, PixelRect],
    painted: Map[SurfaceId, PixelRect],
    hidesBetweenEdges: SurfaceId => Option[PixelRect],
    bleed: PixelRect => PixelRect,
    val steady: Set[SurfaceId] = Set.empty
):

  private def hidden(id: SurfaceId): Option[PixelRect] =
    if steady(id) then painted.get(id) else hidesBetweenEdges(id)

  /** This, and `damage` [[withPanelsOver]], with only those panels steady that would otherwise have rows drawn again
    * under them, and have nothing but kept text under and beside them. What is painted there takes an edge with it, and
    * a part of a curve painted again is not smoothed as the whole is.
    */
  def settled(
    damage: Damage,
    panes: Map[PaneId, PaneFrameRecord],
    overlaysBefore: Map[PaneId, Vector[Option[RowOverlay]]]
  )(dirtyRows: (PanelCover, Damage, PaneId, PaneFrameRecord) => Set[Int]): (PanelCover, Damage) =
    def bands(cover: PanelCover)(damage: Damage): List[PixelRect] =
      panes.toList.flatMap((paneId, record) =>
        dirtyRows(cover, damage, paneId, record).toList.flatMap(record.rowRects.lift)
      )
    def changedOverlays: List[PixelRect] =
      panes.toList.flatMap { (paneId, record) =>
        val before = overlaysBefore.getOrElse(paneId, Vector.empty)
        if before.isEmpty && record.rowOverlays.isEmpty then Nil
        else RowOverlays.changedRows(before, record.rowOverlays).toList.flatMap(record.rowRects.lift)
      }
    val plain = if steady.isEmpty then this else withSteady(Set.empty)
    val named = plain.withPanelsOver(damage)(bands(plain))
    def under(bands: List[PixelRect]) = (id: SurfaceId) =>
      painted.get(id).exists(panel => bands.exists(_.intersects(panel)))
    val onRows =
      steady.filter(id => painted.get(id).exists(panel => panes.values.exists(PanelCover.standsOnRows(panel, _))))
    // A panel that is not steady has rows drawn again under it, and those can run under another beside it.
    @tailrec
    def keepingEdgesOf(ids: Set[SurfaceId]): (PanelCover, Damage) =
      if ids.isEmpty then plain -> named
      else
        val cover     = withSteady(ids)
        val covered   = cover.withPanelsOver(damage)(bands(cover))
        val disturbed = (bands(cover)(covered) ++ changedOverlays).map(PanelCover.withInkBeyond)
        val still     = ids.filterNot(under(disturbed))
        if still == ids then cover -> covered else keepingEdgesOf(still)
    if onRows.exists(under(bands(plain)(named))) then keepingEdgesOf(onRows) else plain -> named

  private def withSteady(ids: Set[SurfaceId]): PanelCover =
    PanelCover(before, painted, hidesBetweenEdges, bleed, ids)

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

  /** As far past its row as ink, and what is repaired of it in the row beside it ([[RowSpillPass.repair]]), can be. */
  private val InkBeyondRowPx = 4

  private def withInkBeyond(band: PixelRect): PixelRect =
    band.copy(yPx = band.yPx - InkBeyondRowPx, heightPx = band.heightPx + 2 * InkBeyondRowPx)

  /** Whether all of `panel` is over rows of one column: room with no row in it is cleared for every frame. */
  private def standsOnRows(panel: PixelRect, pane: PaneFrameRecord): Boolean =
    (pane.rowRects.headOption, pane.rowRects.lastOption) match
      case (Some(first), Some(last)) =>
        panel.yPx >= first.yPx && panel.bottomPx <= last.bottomPx &&
        panel.xPx >= first.xPx && panel.rightPx <= first.rightPx &&
        pane.rowRects.forall(row => row.xPx == first.xPx && row.widthPx == first.widthPx)
      case _ => false

  private val quietLines: Set[SurfaceId] =
    Set(UiSurface.StatusLineSurfaceId, UiSurface.TabBarSurfaceId, UiSurface.MenuBarSurfaceId)

  def of(
    state: AppState,
    context: RenderContext,
    persistenceKey: SurfaceContentIdentity,
    panels: FramePanels,
    chrome: List[PixelRect]
  ): PanelCover =
    PanelCover(
      context.caches.frameState.previousFloatingSurfaceRectsFor(persistenceKey),
      (panels.sites -- quietLines).view.mapValues(_.painted).toMap,
      id => panels.sites.get(id).flatMap(hiddenBy(_, state, context)),
      RendererChromePlan.withBleed(context),
      PanelEdges.steady(state, context, persistenceKey, panels, chrome)
    )

  /** The pixels `site`'s panel paints opaquely, however they stood before. Its rounded corners are not among them:
    * their antialiased edge is composited with what is under it, so that has to be painted afresh. Nor is anything
    * under a panel that lets the page through, or one whose edges do not fall on device pixels.
    */
  private def hiddenBy(site: PanelSite, state: AppState, context: RenderContext): Option[PixelRect] =
    val surface     = context.surface
    val wholePixels = surface.devicePixelScaleX.isWhole && surface.devicePixelScaleY.isWhole
    val cornerPx    = state.persisted.config.scaledUiCornerRadiusPx
    val betweenCorners =
      site.painted.copy(yPx = site.painted.yPx + cornerPx, heightPx = site.painted.heightPx - 2 * cornerPx)
    Option.when(
      wholePixels && PanelEdges.hidesThePage(site, state) && betweenCorners.heightPx > 0
    )(betweenCorners)
