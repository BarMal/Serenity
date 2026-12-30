package com.serenity.ui.renderer

import com.serenity.state.models.{AppState, PaneId}
import com.serenity.ui.layout.*

/** One line-number counter of a pane in a frame. Its row bands are built when first read, then read again by each part
  * of the frame that asks: the looks, the planner's kept bands and spill guards, and the painter.
  */
final class CounterBands(
    state: AppState,
    context: RenderContext,
    paneId: PaneId,
    val snapshot: TextLayoutSnapshot,
    val rect: LayoutRect
):
  lazy val rowBands: Vector[PixelRect] = RendererGutter.counterRowBands(state, context, paneId, snapshot, rect)

  // A measured label is drawn shifted by the inset and fills its background there, on both sides of the counter.
  private lazy val reach = math.ceil(SurfaceTextInset.px(state.persisted.config)).toInt

  private def widened(band: PixelRect): PixelRect =
    band.copy(xPx = band.xPx - reach, widthPx = band.widthPx + 2 * reach)

  /** The bands of the rows `rows` leaves alone, each reaching the inset past the counter on both sides. */
  def keptBands(rows: Repaint[Int]): List[PixelRect] =
    if rows.everything then Nil
    else
      rowBands.toList.zipWithIndex.collect {
        case (band, row) if !rows.includes(row) && band.heightPx > 0 => widened(band)
      }

  /** The top [[RendererGutter.InkSpillPx]] of each band `rows` keeps directly below a band it repaints: the ink a
    * repainted number spills downward reaches only there, and a frame drawn from scratch paints the row below over it.
    * The bands are as wide as [[keptBands]].
    */
  def spillGuards(rows: Repaint[Int]): List[PixelRect] =
    if rows.everything then Nil
    else
      rowBands.indices.toList.collect {
        case row if row > 0 && !rows.includes(row) && rows.includes(row - 1) && rowBands(row).heightPx > 0 =>
          widened(rowBands(row)).copy(heightPx = rowBands(row).heightPx.min(RendererGutter.InkSpillPx))
      }

/** Every pane's line-number counters for one frame, left then right, over the frame's own snapshots. */
final case class FrameCounterBands(byPane: Map[PaneId, List[CounterBands]]):
  def of(paneId: PaneId): List[CounterBands] = byPane.getOrElse(paneId, Nil)

  /** The frame's counter at `rect` when it was built over `snapshot`; otherwise one built for the asker. */
  def counter(
    state: AppState,
    context: RenderContext,
    paneId: PaneId,
    snapshot: TextLayoutSnapshot,
    rect: LayoutRect
  ): CounterBands =
    of(paneId)
      .find(held => held.rect == rect && (held.snapshot eq snapshot))
      .getOrElse(CounterBands(state, context, paneId, snapshot, rect))

object FrameCounterBands:
  val empty: FrameCounterBands = FrameCounterBands(Map.empty)

  def of(state: AppState, context: RenderContext, renderPlan: EditorPaneRenderPlan): FrameCounterBands =
    if !state.chrome.lineNumbers then empty
    else
      FrameCounterBands(renderPlan.layoutContract.panesInOrder.flatMap { (paneId, pane) =>
        renderPlan.snapshots.get(paneId).map { snapshot =>
          paneId -> (pane.lineNumberRect.toList ++ pane.rightLineNumberRect.toList)
            .map(CounterBands(state, context, paneId, snapshot, _))
        }
      }.toMap)
