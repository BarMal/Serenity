package com.serenity.ui.renderer

import com.serenity.state.models.*
import com.serenity.ui.layout.*

/** Which parts of one chrome element a frame repaints: every part, or only those named. */
final case class Repaint[A] private (everything: Boolean, parts: Set[A]):
  def includes(part: A): Boolean = everything || parts.contains(part)

  def nonEmpty: Boolean = everything || parts.nonEmpty

object Repaint:
  def all[A]: Repaint[A]                 = Repaint(everything = true, Set.empty[A])
  def only[A](parts: Set[A]): Repaint[A] = Repaint(everything = false, parts)

/** Where a frame's chrome is: what has something painted in it, and the room below each pane's rows, only cleared. */
final private[renderer] case class ChromeRegions(painted: List[PixelRect], roomsBelowRows: List[PixelRect]):
  lazy val all: List[PixelRect] = painted ++ roomsBelowRows

/** The chrome a frame paints -- spacers, pane headers, line numbers and the pinned status row -- as opposed to the
  * document rows. A persisting surface still holds what the chrome it does not repaint looked like.
  *
  * `columnRails` names, for a multi-column pane, the pane rows ([[ColumnPaneRows]]) whose line-number rail bands the
  * frame repaints; a pane it does not name repaints its rails whole.
  *
  * `slack` names the panes whose room below the last row ([[RendererChromePlan.roomBelowRows]]) the frame repaints.
  */
final case class ChromeRepaint(
    spacers: Boolean,
    statusRow: Boolean,
    headers: Repaint[PaneId],
    lineNumberRows: Map[PaneId, Repaint[Int]],
    columnRails: Map[PaneId, Repaint[Int]] = Map.empty,
    slack: Repaint[PaneId] = Repaint.all
):

  def paintsAny: Boolean =
    spacers || statusRow || headers.nonEmpty || lineNumberRows.values.exists(_.nonEmpty) || columnRails.values.exists(
      _.nonEmpty
    )

  def railRows(paneId: PaneId): Repaint[Int] = columnRails.getOrElse(paneId, Repaint.all[Int])

  def numberRows(paneId: PaneId): Repaint[Int] = lineNumberRows.getOrElse(paneId, Repaint.all[Int])

object ChromeRepaint:
  val Whole: ChromeRepaint = ChromeRepaint(spacers = true, statusRow = true, Repaint.all, Map.empty)

  /** No chrome at all: for a pass that paints only rows. */
  val Nothing: ChromeRepaint =
    ChromeRepaint(
      spacers = false,
      statusRow = false,
      Repaint.only(Set.empty),
      Map.empty,
      Map.empty,
      Repaint.only(Set.empty)
    )

/** The rects chrome is painted into. Chrome kept from an earlier frame is only valid while they hold still.
  *
  * A moved pane rect also repaints every pane row: the tab strip appearing or going away shifts them with no damage a
  * `DamageProducer` transition could report, as it knows the state but not the layout.
  */
final case class ChromeGeometry(
    spacers: List[LayoutRect],
    statusRow: Option[LayoutRect],
    lineNumbers: List[LayoutRect],
    panes: Map[PaneId, EditorPaneLayout]
)

object ChromeGeometry:

  def of(renderPlan: EditorPaneRenderPlan): ChromeGeometry =
    val contract = renderPlan.layoutContract
    ChromeGeometry(
      spacers = contract.sideSpacerRects,
      statusRow = contract.gutterRect,
      lineNumbers = contract.lineNumberRects,
      panes = renderPlan.paneLayouts
    )

/** Decides which chrome a frame must repaint, and which pixels of it the frame keeps.
  *
  * Chrome is a function of state that [[Damage]] already reports: the status row of [[Damage.Chrome]], a header of
  * [[Damage.PaneChrome]], a line number of its own row's damage, and everything else of a layout, theme or config
  * change, which is [[Damage.Everything]]. So a frame needs to repaint only what its damage names, and the rest stays
  * where the persisting surface already holds it.
  */
private[renderer] object RendererChromePlan:

  /** What the frame's panes and this surface's last frame say beyond the damage itself. */
  final case class Signals(
      geometryChanged: Boolean,
      rowsOverflow: Boolean,
      surfaceOverChrome: Boolean,
      lastRowMoved: Map[PaneId, Set[Int]],
      staleSlack: Set[PaneId] = Set.empty,
      numberChanges: Option[PaneId => Option[Set[Int]]] = None,
      columnRails: Boolean = true
  )

  /** The chrome this frame repaints: [[repaintFor]] over [[Signals]] read off the frame's panes and surfaces. */
  def plan(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    persistenceKey: SurfaceContentIdentity,
    damage: Damage,
    dirtyRowsByPane: Map[PaneId, Set[Int]],
    geometryChanged: Boolean,
    movedPanes: Set[PaneId],
    counters: FrameCounterBands,
    regions: ChromeRegions
  ): ChromeRepaint =
    val looks  = LineNumberLooks.of(state, context, renderPlan, dirtyRowsByPane, counters)
    val before = context.caches.frameState.lineNumberLooksFor(persistenceKey)
    context.caches.frameState.rememberLineNumberLooks(persistenceKey, looks.over(before, movedPanes))
    repaintFor(
      renderPlan.layoutContract,
      damage,
      dirtyRowsByPane,
      Signals(
        geometryChanged || !context.surface.addressesPixels,
        rowsOverflow(context, renderPlan, panes, persistenceKey),
        surfacesMayTouch(context, renderPlan, persistenceKey, damage, spoiltTogether(context, regions)),
        lastRowsIfRowCountChanged(context, panes, persistenceKey),
        staleRoomBelowRows(context, renderPlan, panes, persistenceKey, damage),
        Some(paneId => looks.changedRows(before, paneId)),
        RendererGutter.paintsColumnRails(state)
      )
    )

  /** Everything is repainted when the chrome's rects moved or `damage` is `Everything`, and also when it names a
    * surface that may have left pixels over chrome (one that is, or was, over it, or whose place is not known): a panel
    * that opened, moved or closed there is a change nothing here tracks.
    *
    * `rowsOverflow` says glyphs reach past a pane's content rect, into the spacers and a right-hand counter. Chrome a
    * row's ink may have reached is repainted, as it is cleared of that ink only by being repainted.
    */
  def repaintFor(
    contract: EditorLayoutContract,
    damage: Damage,
    dirtyRowsByPane: Map[PaneId, Set[Int]],
    signals: Signals
  ): ChromeRepaint =
    if signals.geometryChanged || Damage.isEverything(damage) || signals.surfaceOverChrome then ChromeRepaint.Whole
    else
      ChromeRepaint(
        spacers = signals.rowsOverflow,
        statusRow = Damage.touchesChrome(damage),
        headers = Repaint.only(Damage.paneChromeIds(damage) ++ dirtyRowsByPane.collect {
          case (id, rows) if rows.contains(0) => id
        }),
        lineNumberRows = contract.panesInOrder.map { (paneId, pane) =>
          paneId ->
            (if signals.rowsOverflow && pane.rightLineNumberRect.isDefined then Repaint.all[Int]
             else
               lineNumberRowsToRepaint(
                 dirtyRowsByPane.get(paneId),
                 signals.lastRowMoved.getOrElse(paneId, Set.empty),
                 signals.numberChanges.filterNot(_ => signals.rowsOverflow).map(_(paneId))
               ))
        }.toMap,
        columnRails =
          if signals.columnRails then dirtyRowsByPane.map((paneId, rows) => paneId -> Repaint.only(rows))
          else Map.empty,
        slack = Repaint.only(signals.staleSlack)
      )

  /** Whether a surface `damage` names may have left pixels in `regions`: it is, or was last frame, over one, or its
    * place is not known.
    */
  def surfacesMayTouch(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    persistenceKey: SurfaceContentIdentity,
    damage: Damage,
    regions: List[PixelRect]
  ): Boolean =
    val contract = renderPlan.layoutContract
    val previous = context.caches.frameState.previousFloatingSurfaceRectsFor(persistenceKey)
    Damage.surfaceIds(damage).exists { surfaceId =>
      val current =
        (if surfaceId == UiSurface.TabBarSurfaceId then contract.tabBarRect.toList
         else if surfaceId == UiSurface.MenuBarSurfaceId then contract.menuBarRect.toList
         else contract.overlayRect(surfaceId).toList ++ contract.panelRect(surfaceId).toList) .map(
          pixelRectOf(context.cellMetrics)
        )
      val places = current ++ previous.get(surfaceId).toList
      places.isEmpty || places.exists(place => regions.exists(_.intersects(place)))
    }

  /** How far, in logical pixels, a row's glyphs can reach past the left and right of its band: antialiasing of a glyph
    * with a negative side bearing. A row is kept with that margin, or the clear would take it.
    */
  val BleedPx: Int = 1

  /** How far under its row a glyph's descender and its antialiasing reach: the pixel the floating-mode scroll check
    * found missing. Kept to that: a bounded repaint of the status row has to stay inside the tenth of the window
    * `RendererRepaintRectsSpec` allows it, which a second pixel would exceed.
    */
  val DescenderBleedPx: Int = 1

  def withBleed(context: RenderContext)(band: PixelRect): PixelRect =
    if context.surface.addressesPixels then band.copy(xPx = band.xPx - BleedPx, widthPx = band.widthPx + 2 * BleedPx)
    else band

  /** A status row with the room under it that a glyph's descender can reach. With floating chrome the gap below the row
    * holds those pixels, so a row that is kept keeps them and a row that is cleared clears them; against the window's
    * bottom edge there is nothing below to take. The window's rows are the layout's own, which a surface cut larger
    * than the layout does not change.
    */
  def withDescenderBleed(context: RenderContext)(band: PixelRect): PixelRect =
    if !context.surface.addressesPixels then band
    else
      val rows       = context.window.fold(context.surface.viewportHeight)(_.height)
      val gridBottom = rows * context.cellMetrics.lineHeight
      val room       = DescenderBleedPx.min((gridBottom - band.yPx - band.heightPx).max(0))
      band.copy(heightPx = band.heightPx + room)

  /** [[withBleed]] without the margin on a side another pane abuts, where it would be that pane's pixels. */
  def withBleedOutsideShared(context: RenderContext, shared: SharedSides)(band: PixelRect): PixelRect =
    if context.surface.addressesPixels then
      val leftPx  = if shared.left then 0 else BleedPx
      val rightPx = if shared.right then 0 else BleedPx
      band.copy(xPx = band.xPx - leftPx, widthPx = band.widthPx + leftPx + rightPx)
    else band

  /** Every place chrome is painted. */
  private[renderer] def regions(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord]
  ): ChromeRegions =
    ChromeRegions(
      paintedRegions(context, renderPlan),
      roomsBelowRows(context, renderPlan, panes, renderPlan.paneLayouts.keySet)
    )

  /** The chrome that is painted whole when a surface has been over any of it. The room below the rows is cleared alone,
    * but at a fractional scale, where its edge and the status row's can share a device pixel.
    */
  private def spoiltTogether(context: RenderContext, regions: ChromeRegions): List[PixelRect] =
    if context.surface.devicePixelScaleX.isWhole && context.surface.devicePixelScaleY.isWhole then regions.painted
    else regions.all

  /** The chrome that has something painted in it, which the room below a pane's rows has not. */
  private def paintedRegions(context: RenderContext, renderPlan: EditorPaneRenderPlan): List[PixelRect] =
    val contract = renderPlan.layoutContract
    val panes = renderPlan.paneLayouts.values.toList.flatMap(layout =>
      List(layout.headerRect, layout.topSpacerRect, layout.bottomSpacerRect)
    )
    val columnRails = renderPlan.paneLayouts.toList.flatMap { (paneId, layout) =>
      renderPlan
        .columnSnapshotsFor(paneId)
        .filter(_.gutterWidthCells > 0)
        .map(ColumnRails.railRect(layout.contentRect, _))
    }
    val toPixels = pixelRectOf(context.cellMetrics)
    (contract.sideSpacerRects ++ contract.lineNumberRects ++ columnRails ++ panes)
      .map(toPixels) ++ contract.gutterRect.map(toPixels).map(withDescenderBleed(context))

  /** The room below a pane's last row, when it is less than a row: the rows are tiled from the top of the content, so
    * what is left of the content rect under the last one is too short for another. Row ink is clipped to the rows
    * ([[RendererPaneContent]]'s `rowsBottomPx`), so only the clear paints it, and a kept one is the background the
    * surface already holds. Taller room, below a short document, is left to be cleared: it is where a row appears.
    */
  private[renderer] def roomBelowRows(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    paneId: PaneId,
    snapshot: TextLayoutSnapshot
  ): Option[PixelRect] =
    roomBelow(context, renderPlan, paneId)(RendererPaneSetup.lastPaneRowRect(_, context, snapshot))

  /** [[roomBelowRows]] for the pane as this frame draws it. A pane with a frame record already has the band of each of
    * its rows, built from the same snapshot and content rect, so the last is read off the record instead of being built
    * again for each of the frame's uses of the room.
    */
  private[renderer] def currentRoomBelowRows(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    paneId: PaneId
  ): Option[PixelRect] =
    renderPlan.snapshots.get(paneId).flatMap { snapshot =>
      roomBelow(context, renderPlan, paneId) { contentRect =>
        panes
          .get(paneId)
          .fold(RendererPaneSetup.lastPaneRowRect(contentRect, context, snapshot))(_.rowRects.lastOption)
      }
    }

  private def roomBelow(context: RenderContext, renderPlan: EditorPaneRenderPlan, paneId: PaneId)(
    lastRowIn: LayoutRect => Option[PixelRect]
  ): Option[PixelRect] =
    for
      layout <- renderPlan.paneLayouts.get(paneId)
      if context.surface.addressesPixels && renderPlan.columnSnapshotsFor(paneId).isEmpty
      last <- lastRowIn(layout.contentRect)
      topPx    = last.yPx + last.heightPx
      bottomPx = context.cellMetrics.toPixelY(layout.contentRect.bottom)
      if bottomPx > topPx && bottomPx - topPx < last.heightPx
    yield PixelRect(last.xPx, topPx, last.widthPx, bottomPx - topPx)

  private def roomsBelowRows(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    paneIds: Set[PaneId]
  ): List[PixelRect] =
    paneIds.toList.flatMap(paneId => currentRoomBelowRows(context, renderPlan, panes, paneId))

  /** The panes whose room below the last row is not the one this surface last drew: a different place, or none known,
    * or one a surface `damage` names is or was over. Only a room kept in the same place holds what is there now.
    */
  private def staleRoomBelowRows(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    persistenceKey: SurfaceContentIdentity,
    damage: Damage
  ): Set[PaneId] =
    val previous = context.caches.frameState.previousSnapshotsFor(persistenceKey)
    panes.keySet.filter { paneId =>
      val now = currentRoomBelowRows(context, renderPlan, panes, paneId)
      now.exists(room =>
        !previous.get(paneId).flatMap(roomBelowRows(context, renderPlan, paneId, _)).contains(room) ||
          surfacesMayTouch(context, renderPlan, persistenceKey, damage, List(room))
      )
    }

  /** Each pane's last row when it showed another number of rows in the frame this surface last drew: the counter below
    * the last row belongs to it, and what lay there then is no longer what lies there now.
    */
  def lastRowsIfRowCountChanged(
    context: RenderContext,
    panes: Map[PaneId, PaneFrameRecord],
    persistenceKey: SurfaceContentIdentity
  ): Map[PaneId, Set[Int]] =
    val previous = context.caches.frameState.previousSnapshotsFor(persistenceKey)
    (for
      (paneId, record) <- panes.toList
      before           <- previous.get(paneId).toList
      if before.visualLines.length != record.rowRects.length
      lastRow <- record.rowRects.indices.lastOption.toList
    yield paneId -> Set(lastRow)).toMap

  /** Whether any pane has a row whose glyphs reach past its content rect, now or in the frame this surface last drew.
    */
  def rowsOverflow(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    persistenceKey: SurfaceContentIdentity
  ): Boolean =
    panes.values.exists(_.overflowingRows.nonEmpty) ||
      context.caches.frameState.previousSnapshotsFor(persistenceKey).exists { (paneId, snapshot) =>
        renderPlan.paneLayouts
          .get(paneId)
          .exists(layout => RendererPaneSetup.overflowingRows(layout.contentRect, context, snapshot).nonEmpty)
      }

  /** A line number repaints with its row, and only if its look changed (`changed`, where the frame compared looks;
    * `None` inside it when nothing to compare with is known, which repaints every dirty row's number). A row the frame
    * moves rather than redraws carries its number with it, and a redrawn row whose number looks the same keeps it. A
    * pane the frame redraws without row records (a markdown lens, an empty buffer) has no rows to pair them with, so
    * its numbers repaint whole.
    */
  private def lineNumberRowsToRepaint(
    dirtyRows: Option[Set[Int]],
    lastRowMoved: Set[Int],
    changed: Option[Option[Set[Int]]]
  ): Repaint[Int] =
    dirtyRows match
      case None       => Repaint.all[Int]
      case Some(rows) => Repaint.only(changed.flatten.fold(rows)(closedOver(rows, _)) ++ lastRowMoved)

  /** The dirty rows whose number changed, with the dirty rows between two of them -- keeping a number that looks the
    * same between two that are repainted only breaks the counter's fill into more pieces -- and the dirty row below
    * each: a repainted number's ink spills into the top of the band below, which a kept band would hold as it was.
    */
  private def closedOver(dirty: Set[Int], changed: Set[Int]): Set[Int] =
    val repainted = dirty.intersect(changed).toVector.sorted
    val filled = repainted
      .zip(repainted.drop(1))
      .flatMap((above, below) => Option.when((above to below).forall(dirty.contains))(above to below).toList.flatten)
      .toSet ++ repainted
    filled ++ filled.map(_ + 1).filter(dirty.contains)

  /** Paints the chrome `repaint` names, in the order a whole frame paints it. */
  def paint(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    repaint: ChromeRepaint,
    rails: FrameColumnRails,
    counters: FrameCounterBands
  ): Unit =
    if repaint.spacers then RendererPaneSetup.renderSpacerColumns(state, context, renderPlan.layoutContract)
    // A counter with no row to repaint paints nothing, as every band of it is kept; walking its rows costs as much as
    // painting them, so it is skipped.
    val numbersToPaint = RendererGutter.paintsColumnRails(state) ||
      renderPlan.layoutContract.panesInOrder.exists((paneId, _) => repaint.numberRows(paneId).nonEmpty)
    if numbersToPaint then
      RendererGutter.renderLineNumbers(
        state,
        context,
        renderPlan,
        repaint.numberRows,
        rails,
        counters,
        repaint.railRows
      )
    if repaint.statusRow then RendererGutter.renderGutter(state, context, renderPlan.layoutContract)

  /** The pixel bands `repaint` leaves alone, to be handed to `clearViewportExcept` so they survive the clear. */
  def preservedRects(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    repaint: ChromeRepaint,
    rails: FrameColumnRails,
    counters: FrameCounterBands
  ): List[PixelRect] =
    val contract = renderPlan.layoutContract
    val editorPaneLayouts =
      state.persisted.layout.orderedPaneIds.filter(state.persisted.layout.editorPanes.contains).flatMap { paneId =>
        renderPlan.paneLayouts.get(paneId).map(paneId -> _)
      }
    val toPixels = pixelRectOf(context.cellMetrics)
    val spacers =
      if repaint.spacers then Nil
      else
        editorPaneLayouts.flatMap((_, layout) =>
          List(
            trimmedTowardsContent(context, toPixels(layout.leftSpacerRect), contentOnRight = true),
            trimmedTowardsContent(context, toPixels(layout.rightSpacerRect), contentOnRight = false)
          )
        ) ++ editorPaneLayouts.flatMap((_, layout) => List(layout.topSpacerRect, layout.bottomSpacerRect)).map(toPixels)
    val statusRow = contract.gutterRect.filter(_ => !repaint.statusRow).toList
    val headers = editorPaneLayouts.collect {
      case (paneId, layout) if !repaint.headers.includes(paneId) =>
        contract.paneHeaderRect(paneId).getOrElse(layout.headerRect)
    }
    val rooms = panes.keys.filterNot(repaint.slack.includes).toSet
    spacers ++ headers.map(toPixels) ++ statusRow.map(toPixels).map(withDescenderBleed(context)) ++
      roomsBelowRows(context, renderPlan, panes, rooms).map(clearOfRowsAbove(context)).filter(_.heightPx > 0) ++
      keptLineNumberBands(state, context, renderPlan, panes, repaint, counters) ++
      keptColumnRailBands(state, repaint, rails)

  /** The room below a pane's last row without the pixels it may share with that row at a scale that is not whole: the
    * row owns them, and the room is background that a clear gives back.
    */
  private[renderer] def clearOfRowsAbove(context: RenderContext)(room: PixelRect): PixelRect =
    if context.surface.devicePixelScaleY.isWhole then room
    else room.copy(yPx = room.yPx + 1, heightPx = room.heightPx - 1)

  /** A side spacer without the margin ([[BleedPx]]) beside the text: a glyph's antialiasing can land a pixel there, and
    * only the row's own redraw clears it. The margin beside a kept row is kept with the row's band; beside a row drawn
    * again, or one that is gone, it is cleared, where a kept spacer would hold the last frame's fringe.
    */
  private def trimmedTowardsContent(context: RenderContext, spacer: PixelRect, contentOnRight: Boolean): PixelRect =
    if !context.surface.addressesPixels then spacer
    else if contentOnRight then spacer.copy(widthPx = (spacer.widthPx - BleedPx).max(0))
    else spacer.copy(xPx = spacer.xPx + BleedPx, widthPx = (spacer.widthPx - BleedPx).max(0))

  /** The rail bands of every multi-column pane's rows that `repaint` leaves alone. */
  private def keptColumnRailBands(state: AppState, repaint: ChromeRepaint, rails: FrameColumnRails): List[PixelRect] =
    if !RendererGutter.paintsColumnRails(state) then Nil
    else
      for
        paneId <- state.persisted.layout.editorPanes.keys.toList
        columns = rails.of(paneId)
        (rail, rows) <- columns.toList.zip(
          ColumnPaneRows.localRepaints(columns.map(_.placement), repaint.railRows(paneId))
        )
        if rail.placement.gutterWidthCells > 0
        band <- rail.keptBands(rows)
      yield band

  /** The line-number bands of each pane's rows that `repaint` leaves alone, in both counters. */
  private def keptLineNumberBands(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    repaint: ChromeRepaint,
    counters: FrameCounterBands
  ): List[PixelRect] =
    for
      (paneId, layout) <- renderPlan.layoutContract.panesInOrder
      record           <- panes.get(paneId).toList
      if state.chrome.lineNumbers
      rect <- layout.lineNumberRect.toList ++ layout.rightLineNumberRect.toList
      band <- counters.counter(state, context, paneId, record.snapshot, rect).keptBands(repaint.numberRows(paneId))
    yield band

  /** The counter pixels a repainted line number must not paint on: the top of each kept row below a repainted one. */
  def guardedGutterBands(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    repaint: ChromeRepaint,
    counters: FrameCounterBands
  ): List[PixelRect] =
    for
      (paneId, layout) <- renderPlan.layoutContract.panesInOrder
      record           <- panes.get(paneId).toList
      if state.chrome.lineNumbers
      rect <- layout.lineNumberRect.toList ++ layout.rightLineNumberRect.toList
      band <- counters.counter(state, context, paneId, record.snapshot, rect).spillGuards(repaint.numberRows(paneId))
    yield band

  def pixelRectOf(cellMetrics: CellMetrics)(rect: LayoutRect): PixelRect =
    val leftPx = cellMetrics.toPixelX(rect.x)
    val topPx  = cellMetrics.toPixelY(rect.y)
    PixelRect(leftPx, topPx, cellMetrics.toPixelX(rect.right) - leftPx, cellMetrics.toPixelY(rect.bottom) - topPx)
