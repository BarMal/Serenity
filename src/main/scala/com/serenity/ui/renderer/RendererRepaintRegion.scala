package com.serenity.ui.renderer

import com.serenity.state.models.*
import com.serenity.ui.layout.*

/** Which pixels a bounded repaint has to publish, once [[RendererFramePlanner]] has decided a frame may be bounded at
  * all. The frame redraws the dirty rows and whatever chrome its damage names ([[ChromeRepaint]]), and keeps the rest,
  * so these rects only decide which of its pixels reach the screen.
  */
private[renderer] object RendererRepaintRegion:

  /** Each dirty row's band with the margin a frame keeps with its row ([[RendererChromePlan.withBleed]]: a glyph's
    * antialiasing can land a pixel past the column), the line-number cells beside the active pane's dirty rows (a
    * number changes only with its row, so it repaints with it), the pinned status row when `damage` names
    * [[Damage.Chrome]], and the header of each pane a [[Damage.PaneChrome]] names, the tab strip when `damage` names
    * it, and the scrollbar column of each pane whose bar the screen shows differently ('scrollbarTracks') -- coalesced
    * into a few disjoint rects, so a caret row and the status row far below it stay two narrow rects rather than one
    * spanning every row between them.
    */
  def rects(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panes: Map[PaneId, PaneFrameRecord],
    damage: Damage,
    dirtyRows: (PaneId, PaneFrameRecord) => Set[Int],
    scrollbarTracks: List[PixelRect],
    rails: FrameColumnRails
  ): List[PixelRect] =
    val contract = renderPlan.layoutContract
    val rowRects = panes.toList.flatMap {
      case (paneId, record) =>
        val lineNumberRows =
          renderPlan.paneLayouts
            .get(paneId)
            .toList
            .flatMap(pane => pane.lineNumberRect.toList ++ pane.rightLineNumberRect.toList)
            .map(RendererPaneSetup.paneRowRects(_, context, record.snapshot))
        val dirty = dirtyRows(paneId, record)
        dirty.toList.flatMap { row =>
          record.rowRects.lift(row).map(RendererChromePlan.withBleed(context)).toList ++
            lineNumberRows.flatMap(_.lift(row))
        } ++ columnRailRects(rails.of(paneId), dirty)
    }
    val statusRow = contract.gutterRect.filter(_ => Damage.touchesChrome(damage))
    val toPixels  = RendererChromePlan.pixelRectOf(context.cellMetrics)
    val headers   = Damage.paneChromeIds(damage).toList.flatMap(contract.paneHeaderRect)
    val tabBar    = contract.tabBarRect.filter(_ => Damage.touchesTabBar(damage))
    val menuBar   = contract.menuBarRect.filter(_ => Damage.touchesMenuBar(damage))
    PixelRect.coalesced(
      rowRects ++ scrollbarTracks ++ (headers ++ tabBar.toList ++ menuBar.toList).map(toPixels) ++
        statusRow.toList.map(toPixels).map(RendererChromePlan.withDescenderBleed(context)),
      PixelRect.RepaintRectLimit
    )

  /** The rail bands of a multi-column pane's dirty rows, and the band under each column's last row. */
  private def columnRailRects(rails: Vector[ColumnRail], dirtyRows: Set[Int]): List[PixelRect] =
    for
      (rail, rows) <- rails.toList.zip(ColumnPaneRows.localRows(rails.map(_.placement), Some(dirtyRows)))
      if rail.placement.gutterWidthCells > 0
      band <- rows.toList.flatMap(_.toList).flatMap(rail.rowBands.lift) ++ rail.unownedBands
    yield band
