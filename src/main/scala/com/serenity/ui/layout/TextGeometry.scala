package com.serenity.ui.layout

import com.serenity.state.models.*

/** One painted row of an editor pane: the span of its document line it shows, where it is drawn, and the x of each
  * caret stop from `startColumn` to `endColumn` inclusive, all in surface pixels.
  */
final case class RowGeometry(
    bufferLine: Int,
    startColumn: Int,
    endColumn: Int,
    rect: PixelRect,
    caretXsPx: Vector[Int]
)

/** Where an editor pane's text is painted, read from the scene a frame was painted from (#2971). The renderer places
  * its caret here, so what is painted and what is asked about cannot disagree; the IME's candidate window, a screen
  * reader's character bounds and, later, AccessKit's text runs all ask here too. Only the rows a frame lays out are
  * known: a position scrolled out of view answers nothing, which is what platform accessibility APIs expect of text off
  * screen, and keeps every answer's cost to the rows on screen.
  *
  * `measuresText` is whether the surface measures text (`RendererPaneSetup.usesMeasuredDrawing`): a measured layout on
  * a surface that cannot measure is painted on the cell grid, and so is asked about on it.
  */
object TextGeometry:

  /** Where a snapshot is painted: `rect` holds its text, `band` the whole of its column, line-number rail included. */
  final private case class Placed(snapshot: TextLayoutSnapshot, rect: LayoutRect, band: LayoutRect)

  final private case class Region(snapshot: TextLayoutSnapshot, rect: LayoutRect, rows: TextRowMetrics)

  /** The caret `position` is painted as in pane `paneId`, or `None` when the pane does not paint it. */
  def caretRect(
    scene: UiSceneSnapshot,
    paneId: PaneId,
    position: CursorPosition,
    cellMetrics: CellMetrics,
    measuresText: Boolean
  ): Option[PixelRect] =
    regionFor(scene, paneId, position, cellMetrics, measuresText).flatMap { region =>
      caretPlacement(position, region.rect, cellMetrics, region.snapshot, region.rows).collect {
        case (row, rect) if region.rows.lineFits(row) => rect
      }
    }

  /** The rects `[from, to)` is painted across, one per visual row, each from the first character's caret to the one
    * after the last. Hidden characters (Markdown markers the view does not draw) take no width, and a row of the range
    * that shows nothing of it gives no rect.
    */
  def rangeRects(
    scene: UiSceneSnapshot,
    paneId: PaneId,
    from: CursorPosition,
    to: CursorPosition,
    cellMetrics: CellMetrics,
    measuresText: Boolean
  ): List[PixelRect] =
    if !before(from, to) then Nil
    else
      regions(scene, paneId, cellMetrics, measuresText).toList.flatMap { region =>
        val leftPx  = cellMetrics.toPixelX(region.rect.x)
        val rightPx = cellMetrics.toPixelX(region.rect.right)
        region.snapshot.visualLines.zipWithIndex.toList.flatMap { (line, row) =>
          val inRange = line.bufferLine >= from.line && line.bufferLine <= to.line && region.rows.lineFits(row)
          val start   = if line.bufferLine == from.line then from.column.max(line.startColumn) else line.startColumn
          val end     = if line.bufferLine == to.line then to.column.min(line.endColumn) else line.endColumn
          Option
            .when(inRange && start < end) {
              val startPx = (leftPx + math.round(line.xForColumn(start).getOrElse(line.widthPx))).max(leftPx)
              val endPx   = (leftPx + math.round(line.xForColumn(end).getOrElse(line.widthPx))).min(rightPx)
              PixelRect(startPx, region.rows.cursorTopPx(row), endPx - startPx, region.rows.rowHeightPx(row))
            }
            .filter(_.widthPx > 0)
        }
      }

  /** The position a surface pixel lands on in pane `paneId`: the column whose caret is nearest on the row that owns it.
    * The inverse of [[caretRect]] for a point inside a caret's row.
    */
  def positionAt(
    scene: UiSceneSnapshot,
    paneId: PaneId,
    pixelX: Int,
    pixelY: Int,
    cellMetrics: CellMetrics,
    measuresText: Boolean
  ): Option[CursorPosition] =
    nearest(placements(scene, paneId), pixelX, cellMetrics).flatMap { placed =>
      val region = this.region(placed.snapshot, placed.rect, cellMetrics, measuresText)
      val xPx    = (pixelX - cellMetrics.toPixelX(region.rect.x)).toFloat.max(0.0f)
      // Below the last painted row is nearest that row, on the cell grid as on measured rows (#1547).
      val row = region.rows.visualRowAt(pixelY).min(region.snapshot.visualLines.length - 1).max(0)
      region.snapshot.cursorForVisualRowAndXPx(row, xPx)
    }

  /** The rows pane `paneId` paints, top to bottom and column by column: what an accessibility tree's text runs are. */
  def visibleRows(
    scene: UiSceneSnapshot,
    paneId: PaneId,
    cellMetrics: CellMetrics,
    measuresText: Boolean
  ): Vector[RowGeometry] =
    regions(scene, paneId, cellMetrics, measuresText).flatMap { region =>
      val leftPx = cellMetrics.toPixelX(region.rect.x)
      region.snapshot.visualLines.zipWithIndex.collect {
        case (line, row) if region.rows.lineFits(row) =>
          val xs = (line.startColumn to line.endColumn).toVector.map(column =>
            leftPx + math.round(line.xForColumn(column).getOrElse(line.widthPx))
          )
          val startPx = xs.headOption.getOrElse(leftPx)
          val endPx   = xs.lastOption.getOrElse(startPx)
          RowGeometry(
            line.bufferLine,
            line.startColumn,
            line.endColumn,
            PixelRect(startPx, region.rows.cursorTopPx(row), endPx - startPx, region.rows.rowHeightPx(row)),
            xs
          )
      }
    }

  private def before(a: CursorPosition, b: CursorPosition): Boolean =
    a.line < b.line || (a.line == b.line && a.column < b.column)

  /** Where each of the pane's snapshots is painted: its columns in column mode, else its one snapshot. */
  private def placements(scene: UiSceneSnapshot, paneId: PaneId): Vector[Placed] =
    scene.paneLayouts.get(paneId).map(_.contentRect).toVector.flatMap { contentRect =>
      val columns = scene.columnSnapshots.getOrElse(paneId, Vector.empty)
      if columns.isEmpty then scene.textSnapshots.get(paneId).map(Placed(_, contentRect, contentRect)).toVector
      else
        columns.map(placement =>
          Placed(placement.snapshot, columnRect(contentRect, placement), columnBand(contentRect, placement))
        )
    }

  /** Every painted text region of the pane, with its rows measured. */
  private def regions(
    scene: UiSceneSnapshot,
    paneId: PaneId,
    cellMetrics: CellMetrics,
    measuresText: Boolean
  ): Vector[Region] =
    placements(scene, paneId).map(placed => region(placed.snapshot, placed.rect, cellMetrics, measuresText))

  private def regionFor(
    scene: UiSceneSnapshot,
    paneId: PaneId,
    position: CursorPosition,
    cellMetrics: CellMetrics,
    measuresText: Boolean
  ): Option[Region] =
    scene.paneLayouts.get(paneId).map(_.contentRect).flatMap { contentRect =>
      val columns = scene.columnSnapshots.getOrElse(paneId, Vector.empty)
      val placed =
        if columns.isEmpty then scene.textSnapshots.get(paneId).map(_ -> contentRect)
        else owningColumn(columns, position).map(placement => placement.snapshot -> columnRect(contentRect, placement))
      placed.map((snapshot, rect) => region(snapshot, rect, cellMetrics, measuresText))
    }

  private def region(
    snapshot: TextLayoutSnapshot,
    rect: LayoutRect,
    cellMetrics: CellMetrics,
    measuresText: Boolean
  ): Region =
    Region(
      snapshot,
      rect,
      TextRowMetrics.forSnapshot(rect, cellMetrics, snapshot, snapshot.usesMeasuredLayout && measuresText)
    )

  /** The placement whose band holds `pixelX`, or the nearest one; ties go to the left, as reading order does. A point
    * on a column's line-number rail is in that column's band, so it lands on the start of that column's row. Chosen
    * before any rows are measured, so a click measures only the column it lands in.
    */
  private def nearest(placements: Vector[Placed], pixelX: Int, cellMetrics: CellMetrics): Option[Placed] =
    placements.minByOption { placed =>
      val left  = cellMetrics.toPixelX(placed.band.x)
      val right = cellMetrics.toPixelX(placed.band.right)
      if pixelX < left then left - pixelX else if pixelX >= right then pixelX - right + 1 else 0
    }

  /** Where a caret at `position` is drawn within `rect`, and on which visual row: the pixel rect it fills, clipped to
    * the pane. Shared by painting and by anything that must hang off the painted caret (a floating surface's anchor),
    * so the two cannot disagree about the caret's row or column.
    */
  def caretPlacement(
    position: CursorPosition,
    rect: LayoutRect,
    cellMetrics: CellMetrics,
    snapshot: TextLayoutSnapshot,
    rowMetrics: TextRowMetrics
  ): Option[(Int, PixelRect)] =
    calculateCursorVisualPosition(position, snapshot).flatMap {
      case (visualLine, xPx) =>
        val caretWidthPx = math.max(2, math.round(cellMetrics.charWidth * 0.12f))
        val screenXPx    = cellMetrics.toPixelX(rect.x) + math.round(xPx)
        val screenYPx    = rowMetrics.cursorTopPx(visualLine)
        // Caret is as tall as the row it sits on, so on a heading line it grows with the heading (#1542 prose scale).
        val caretHeightPx = rowMetrics.rowHeightPx(visualLine)
        caretWithin(rect, cellMetrics, screenXPx, caretWidthPx).map((caretXPx, widthPx) =>
          visualLine -> PixelRect(caretXPx, screenYPx, widthPx, caretHeightPx)
        )
    }

  /** The (visual-row index, caret x) the caret is drawn at. Row selection is delegated to
    * [[com.serenity.state.models.NavigationGeometry.visualRowIndexFor]] -- the same lookup vertical navigation uses --
    * so the caret is never painted on a different wrapped row than Up/Down moves from at a wrap boundary (the "stuck
    * until nudged left/right" bug). Previously this used `collectFirst` (the *earlier* row at a boundary) while
    * navigation used `.lastOption` (the later row), so the two disagreed.
    */
  private def calculateCursorVisualPosition(
    cursor: CursorPosition,
    snapshot: TextLayoutSnapshot
  ): Option[(Int, Float)] =
    snapshot.navigationGeometry.visualRowIndexFor(cursor).map { visualIndex =>
      val line = snapshot.visualLines(visualIndex)
      val xPx  = line.xForColumn(cursor.column).getOrElse(line.widthPx)
      (visualIndex, xPx)
    }

  /** The column a caret belongs to. A wrapped line that continues into the next column leaves a cursor on the boundary
    * column matching both: the end of the earlier column's last row and the start of the later column's first. The
    * cursor's [[RowAffinity]] settles it exactly as it does between two rows of one snapshot -- downstream (the
    * default) is the later column, upstream the earlier -- so only one column paints it, and a terminal's single
    * hardware cursor is never placed from the wrong one.
    */
  def owningColumn(
    columnPlacements: Vector[ColumnSnapshotPlacement],
    position: CursorPosition
  ): Option[ColumnSnapshotPlacement] =
    val holding = columnPlacements.filter(_.snapshot.navigationGeometry.visualRowIndexFor(position).isDefined)
    position.rowAffinity match
      case RowAffinity.Upstream   => holding.headOption
      case RowAffinity.Downstream => holding.lastOption

  def caretWithin(
    rect: LayoutRect,
    cellMetrics: CellMetrics,
    desiredXPx: Int,
    desiredWidthPx: Int
  ): Option[(Int, Int)] =
    val leftXPx  = cellMetrics.toPixelX(rect.x)
    val rightXPx = cellMetrics.toPixelX(rect.right)
    val widthPx  = math.min(math.max(1, desiredWidthPx), rightXPx - leftXPx)
    Option.when(widthPx > 0)(desiredXPx.max(leftXPx).min(rightXPx - widthPx) -> widthPx)

  /** A column's text band within the pane: past its line-number rail, and no wider than what the pane has left. */
  private def columnBand(contentRect: LayoutRect, placement: ColumnSnapshotPlacement): LayoutRect =
    val leftX = contentRect.x + placement.xOffsetCells
    contentRect.copy(x = leftX, width = math.max(0, math.min(placement.columnWidthCells, contentRect.right - leftX)))

  def columnRect(contentRect: LayoutRect, placement: ColumnSnapshotPlacement): LayoutRect =
    val leftX     = contentRect.x + placement.xOffsetCells + placement.gutterWidthCells
    val bandWidth = math.max(0, placement.columnWidthCells - placement.gutterWidthCells)
    val width     = math.min(bandWidth, math.max(0, contentRect.right - leftX))
    contentRect.copy(x = leftX, width = math.max(0, width))
