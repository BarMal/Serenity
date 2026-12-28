package com.serenity.ui.renderer

import com.serenity.state.models.PaneId
import com.serenity.ui.layout.*

/** The pixels of a multi-column pane's line-number rails, which a frame repaints a row band at a time.
  *
  * A row owns its rail band from where its label starts to where the next row's does, so the ink a label spills into
  * the gap beside it stays with it. The band under the last row is owned by no row and is repainted every frame: it is
  * the one place a column that gained or lost a row changes without a row of it being dirty.
  */
private[renderer] object ColumnRails:

  def railRect(contentRect: LayoutRect, placement: ColumnSnapshotPlacement): LayoutRect =
    LayoutRect(
      contentRect.x + placement.xOffsetCells,
      contentRect.y,
      placement.gutterWidthCells,
      contentRect.height
    )

  def rowBands(context: RenderContext, rail: LayoutRect, snapshot: TextLayoutSnapshot): Vector[PixelRect] =
    tiled(
      RendererPaneSetup.paneRowRects(rail, context, snapshot),
      RendererChromePlan.pixelRectOf(context.cellMetrics)(rail),
      lastOwnsRest = false
    )

  /** `rows` stretched to meet, each from its own top (the first from the top of `bounds`) to the next one's. A layout
    * can hold rows past the bottom of `bounds`: those get no height, as the pixels there are another part's.
    */
  def tiled(rows: Vector[PixelRect], bounds: PixelRect, lastOwnsRest: Boolean): Vector[PixelRect] =
    rows.indices.toVector.map { index =>
      val row  = rows(index)
      val rest = if lastOwnsRest then bounds.bottomPx.max(row.bottomPx) else row.bottomPx
      val from = (if index == 0 then bounds.yPx.min(row.yPx) else row.yPx).min(bounds.bottomPx)
      val to   = rows.lift(index + 1).fold(rest)(_.yPx.max(row.bottomPx)).min(bounds.bottomPx)
      row.copy(yPx = from, heightPx = (to - from).max(0))
    }

/** One e-reader column's line-number rail in a frame. Its bands are built when first read, then read again by each part
  * of the frame that asks: the planner's kept and repainted bands and the painter's.
  */
final class ColumnRail(
    context: RenderContext,
    contentRect: LayoutRect,
    val placement: ColumnSnapshotPlacement
):
  val rect: LayoutRect = ColumnRails.railRect(contentRect, placement)

  lazy val rowBands: Vector[PixelRect] = ColumnRails.rowBands(context, rect, placement.snapshot)

  /** The rail pixels no row owns. */
  lazy val unownedBands: List[PixelRect] =
    PixelRect.uncoveredWithin(RendererChromePlan.pixelRectOf(context.cellMetrics)(rect), rowBands.toList)

  /** The bands of the rows `rows` leaves alone. */
  def keptBands(rows: Repaint[Int]): List[PixelRect] =
    if rows.everything then Nil
    else
      rowBands.toList.zipWithIndex.collect {
        case (band, row) if !rows.includes(row) && band.heightPx > 0 => band
      }

/** Every multi-column pane's [[ColumnRail]]s for one frame, in the order of the pane's column placements. */
final case class FrameColumnRails(byPane: Map[PaneId, Vector[ColumnRail]]):
  def of(paneId: PaneId): Vector[ColumnRail] = byPane.getOrElse(paneId, Vector.empty)

object FrameColumnRails:
  val empty: FrameColumnRails = FrameColumnRails(Map.empty)

  def of(context: RenderContext, renderPlan: EditorPaneRenderPlan): FrameColumnRails =
    FrameColumnRails(renderPlan.columnSnapshots.flatMap { (paneId, placements) =>
      renderPlan.paneLayouts
        .get(paneId)
        .map(layout => paneId -> placements.map(ColumnRail(context, layout.contentRect, _)))
    })
