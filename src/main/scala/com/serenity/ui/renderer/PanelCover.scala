package com.serenity.ui.renderer

import scala.annotation.tailrec

import cats.syntax.semigroup.catsSyntaxSemigroup
import com.serenity.state.models.{AppState, Damage, PaneId, SurfaceId, UiSurface}
import com.serenity.ui.layout.PixelRect

/** Where each panel stood when these pixels were last painted, and what of that it hides again in this frame. A row it
  * goes on hiding can be kept, though its band holds the panel's pixels: the panel is painted over them, and the row is
  * repainted once the panel leaves it.
  *
  * `keptEdges` are the edges of the panels whose own are not painted again ([[PanelEdges]]): such a panel hides all it
  * stands on.
  */
final private[renderer] class PanelCover(
    before: Map[SurfaceId, PixelRect],
    painted: Map[SurfaceId, PixelRect],
    hidesBetweenEdges: SurfaceId => Option[PixelRect],
    bleed: PixelRect => PixelRect,
    val keptEdges: Map[SurfaceId, List[PixelRect]] = Map.empty
):

  private def hidden(id: SurfaceId): Option[PixelRect] =
    if keptEdges.contains(id) then painted.get(id) else hidesBetweenEdges(id)

  /** This, and `damage` [[withPanelsOver]], with the edges kept only of panels with nothing but kept text under and
    * beside them. What is painted there takes the edge with it, and a part of a curve painted again is not smoothed as
    * the whole is.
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
      panes.toList.flatMap((paneId, record) =>
        RowOverlays
          .changedRows(overlaysBefore.getOrElse(paneId, Vector.empty), record.rowOverlays)
          .toList
          .flatMap(record.rowRects.lift)
      )
    if keptEdges.isEmpty then this -> withPanelsOver(damage)(bands(this))
    else
      val named     = withPanelsOver(damage)(bands(this))
      val disturbed = (bands(this)(named) ++ changedOverlays).map(PanelCover.withInkBeyond)
      def undisturbed(panel: PixelRect): Boolean =
        !disturbed.exists(_.intersects(panel)) && panes.values.exists(PanelCover.standsOnRows(panel, _))
      val still = keptEdges.filter((id, _) => painted.get(id).exists(undisturbed))
      if still.size == keptEdges.size then this -> named
      else
        val cover = PanelCover(before, painted, hidesBetweenEdges, bleed, still)
        cover -> cover.withPanelsOver(damage)(bands(cover))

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
    pane.rowRects.headOption.exists(first =>
      pane.rowRects.forall(row => row.xPx == first.xPx && row.widthPx == first.widthPx) &&
        PixelRect.unionOf(pane.rowRects).exists(rows => rows.intersection(panel).contains(panel))
    )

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
