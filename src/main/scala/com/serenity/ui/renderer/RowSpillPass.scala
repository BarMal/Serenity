package com.serenity.ui.renderer

import com.serenity.diagnostics.FrameCounter
import com.serenity.state.models.{AppState, PaneId}
import com.serenity.ui.layout.PixelRect

/** The frame's side of row ink (#2662, #2882): what each pane's rows spilled when last painted, what the frame paints
  * again beside them, the strips a redrawn row's changed ink leaves on kept rows, and what to remember for next time.
  */
private[renderer] object RowSpillPass:

  /** Each pane's rows and what they spilled when last painted, from the spills `owner`'s surface remembers. */
  def inkOf(
    context: RenderContext,
    owner: SurfaceContentIdentity,
    panes: Map[PaneId, PaneFrameRecord]
  ): Map[PaneId, PaneRowInk] =
    val remembered = context.caches.frameState.rowSpillsFor(owner)
    panes.map { (paneId, record) =>
      val spills = remembered.getOrElse(paneId, PaneSpills.Empty)
      // A column-mode pane's record numbers its rows across the columns, as its snapshot lists them.
      val lines = record.snapshot.visualLines
      paneId -> PaneRowInk(
        record.rowRects,
        row => lines.lift(row).flatMap(line => spills.spillOf(RowKey.of(line))),
        spills.reachPx
      )
    }

  /** What each pane needs of row ink this frame ([[RowInkMode]]), from the spills `owner`'s surface remembers. A pane
    * the frame does not name in `dirtyRowsByPane` is painted whole.
    */
  def inkModesOf(
    context: RenderContext,
    owner: SurfaceContentIdentity,
    panes: Map[PaneId, PaneFrameRecord],
    dirtyRowsByPane: Map[PaneId, Set[Int]]
  ): Map[PaneId, RowInkMode] =
    val remembered = context.caches.frameState.rowSpillsFor(owner)
    val held       = context.caches.frameState.previousSnapshotsFor(owner)
    panes.map { (paneId, record) =>
      paneId -> RowInkMode.of(
        record.rowRects.length,
        dirtyRowsByPane.getOrElse(paneId, record.rowRects.indices.toSet),
        heldInside = held.contains(paneId) && remembered.get(paneId).exists(_.shownInside)
      )
    }

  /** What the frame clears beside its rows: every place chrome is painted when it paints any, and the part of each pane
    * its rows do not fill, less the pixels the frame keeps.
    */
  def repaintedChrome(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    chrome: ChromeRepaint,
    preserved: List[PixelRect]
  ): List[PixelRect] =
    val untouched = PreservedPixels.joinedRows(preserved)
    val painted   = if chrome.paintsAny then RendererChromePlan.regions(context, renderPlan, panes) else Nil
    (painted ++ panes.flatMap((paneId, record) => emptyBelow(context, renderPlan, paneId, record))).flatMap(region =>
      untouched.foldLeft(List(region))((pieces, hole) => pieces.flatMap(PreservedPixels.outside(_, hole)))
    )

  /** From the last row of each of a pane's columns to the bottom of its content. */
  private def emptyBelow(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    paneId: PaneId,
    record: PaneFrameRecord
  ): List[PixelRect] =
    renderPlan.paneLayouts.get(paneId).toList.flatMap { layout =>
      val contentBottomPx = context.cellMetrics.toPixelY(layout.contentRect.bottom)
      record.rowRects
        .groupMapReduce(_.xPx)(identity)((a, b) => if a.bottomPx >= b.bottomPx then a else b)
        .values
        .filter(_.bottomPx < contentBottomPx)
        .map(last => last.copy(yPx = last.bottomPx, heightPx = contentBottomPx - last.bottomPx))
    }

  /** The pixels whose rows' spills are worth recording: those of a surface that keeps them from frame to frame and can
    * keep a frame's painting off them, which is what lets a later frame leave a row that spills nothing unpainted.
    */
  def owner(context: RenderContext, framePlan: Option[FramePlan]): Option[SurfaceContentIdentity] =
    framePlan
      .flatMap(_ => context.surface.persistentContentKey)
      .filter(_ => PreservedPixels.clipsKeptPixels(context.surface))

  /** Puts back the strips of kept rows where a redrawn row's ink was before or is now ([[SpillRepair]], #2882): the
    * frame kept its painting off those rows, so they still show the ink the redrawn row had. Each strip is cleared and
    * painted again from the rows whose ink lands in it, and their ghosts, as a frame drawn from scratch paints them.
    */
  def repair(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    plan: FramePlan,
    keptOff: PreservedPixels,
    painted: PaintedRowSpills
  ): Unit =
    val nothing   = plan.rowInk.keys.map(_ -> Set.empty[Int]).toMap
    val snapshots = renderPlan.recordSnapshots
    val onScreen  = context.caches.frameState.rowSpillsShownOn(context.surface.screenIdentity)
    plan.rowInk.foreach { (paneId, held) =>
      for
        redrawn  <- plan.dirtyRowsByPane.get(paneId)
        snapshot <- snapshots.get(paneId)
      do
        val measured = painted.byPane.getOrElse(paneId, Map.empty)
        def paintedSpill(row: Int): Option[RowSpill] =
          snapshot.visualLines
            .lift(row)
            .fold(Some(RowSpill.Inside))(line => measured.getOrElse(RowKey.of(line), Some(RowSpill.Inside)))
        val shown = onScreen.getOrElse(paneId, PaneSpills.Empty)
        def shownSpill(row: Int): RowSpill =
          snapshot.visualLines.lift(row).flatMap(line => shown.spillOf(RowKey.of(line))).getOrElse(RowSpill.Inside)
        val ink = held.copy(spillOf = row => held.spillOf(row).map(_.furthest(shownSpill(row))))
        // On a quiet pane every row was last painted inside its band, and bands abut, so a strip to repair needs a
        // redrawn row that now paints past its own, or that the screen shows doing so.
        val untouched = plan.inkModes.get(paneId).contains(RowInkMode.Quiet) &&
          redrawn.forall(row => paintedSpill(row).contains(RowSpill.Inside) && shownSpill(row) == RowSpill.Inside)
        if !untouched then
          SpillRepair.of(ink, redrawn, paintedSpill).foreach { repair =>
            context.caches.frameCounters.add(FrameCounter.SpillRepairs, 1L)
            val rows = nothing.updated(paneId, repair.rows)
            keptOff.repairing(repair.strip, state.persisted.theme.background) {
              // The frame's own pass has counted these rows; a repair paints them again into a strip.
              RendererPaneContent.renderEditorPanes(
                state,
                context,
                renderPlan,
                rows,
                ChromeRepaint.Nothing,
                countsRows = false
              )
              RendererChapterGhosts.render(state, context, renderPlan, rows)
            }
          }
    }

  /** Each pane's spills from now on ([[RowSpillMemory.next]]), for the rows it shows: every column's, for a pane laid
    * out in columns.
    */
  def remember(
    context: RenderContext,
    owner: SurfaceContentIdentity,
    renderPlan: EditorPaneRenderPlan,
    painted: PaintedRowSpills,
    inkModes: Map[PaneId, RowInkMode]
  ): Unit =
    val previous = context.caches.frameState.rowSpillsFor(owner)
    val measured = painted.byPane
    val next = renderPlan.recordSnapshots.map { (paneId, snapshot) =>
      val paneMeasured = measured.getOrElse(paneId, Map.empty)
      val shown        = snapshot.visualLines.view.map(RowKey.of)
      val after = RowSpillMemory.next(
        previous.getOrElse(paneId, PaneSpills.Empty),
        shown,
        snapshot.visualLines.length,
        paneMeasured
      )
      paneId -> RowSpillMemory.settled(after, inkModes.getOrElse(paneId, RowInkMode.Reaching), shown, paneMeasured)
    }
    context.caches.frameState.rememberRowSpills(owner, next)
    context.caches.frameState.rememberRowSpillsShown(context.surface.screenIdentity, next)
