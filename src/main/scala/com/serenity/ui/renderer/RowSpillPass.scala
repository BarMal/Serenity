package com.serenity.ui.renderer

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
    panes: Map[PaneId, PaneFrameRecord],
    ghostPaneIds: Set[PaneId]
  ): Map[PaneId, PaneRowInk] =
    val remembered = context.caches.frameState.rowSpillsFor(owner)
    panes.map { (paneId, record) =>
      // A chapter ghost is painted by a pass of its own, which does not record where its ink went.
      val spills = remembered.get(paneId).filterNot(_ => ghostPaneIds.contains(paneId)).getOrElse(PaneSpills.Empty)
      val lines  = record.snapshot.visualLines
      paneId -> PaneRowInk(
        record.rowRects,
        row => lines.lift(row).flatMap(line => spills.spillOf(RowKey.of(line))),
        spills.reachPx
      )
    }

  /** The chrome the frame clears and paints again: every place chrome is painted, less the pixels the frame keeps. */
  def repaintedChrome(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    chrome: ChromeRepaint,
    preserved: List[PixelRect]
  ): List[PixelRect] =
    if !chrome.paintsAny then Nil
    else
      val untouched = PreservedPixels.joinedRows(preserved)
      RendererChromePlan
        .regions(context, renderPlan, panes)
        .flatMap(region =>
          untouched.foldLeft(List(region))((pieces, hole) => pieces.flatMap(PreservedPixels.outside(_, hole)))
        )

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
    val nothing = plan.rowInk.keys.map(_ -> Set.empty[Int]).toMap
    plan.rowInk.foreach { (paneId, ink) =>
      for
        redrawn  <- plan.dirtyRowsByPane.get(paneId)
        snapshot <- renderPlan.snapshots.get(paneId)
        if renderPlan.columnSnapshotsFor(paneId).isEmpty
      do
        val measured = painted.byPane.getOrElse(paneId, Map.empty)
        def paintedSpill(row: Int): Option[RowSpill] =
          snapshot.visualLines
            .lift(row)
            .fold(Some(RowSpill.Inside))(line => measured.getOrElse(RowKey.of(line), Some(RowSpill.Inside)))
        SpillRepair.of(ink, redrawn, paintedSpill).foreach { repair =>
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

  /** Each pane's spills from now on ([[RowSpillMemory.next]]), for the rows it shows. A pane laid out in columns
    * records none, and keeps none.
    */
  def remember(
    context: RenderContext,
    owner: SurfaceContentIdentity,
    renderPlan: EditorPaneRenderPlan,
    painted: PaintedRowSpills
  ): Unit =
    val previous = context.caches.frameState.rowSpillsFor(owner)
    val measured = painted.byPane
    val next = renderPlan.snapshots.collect {
      case (paneId, snapshot) if renderPlan.columnSnapshotsFor(paneId).isEmpty =>
        paneId -> RowSpillMemory.next(
          previous.getOrElse(paneId, PaneSpills.Empty),
          snapshot.visualLines.map(RowKey.of),
          snapshot.visualLines.length,
          measured.getOrElse(paneId, Map.empty)
        )
    }
    context.caches.frameState.rememberRowSpills(owner, next)
