package com.serenity.ui.layout

import com.serenity.markdown.MarkdownTableColumns.Alignment
import com.serenity.markdown.{MarkdownBlockSpans, MarkdownTableColumns}
import com.serenity.state.models.{MeasuredRow, TextCaretStop}
import com.serenity.ui.layout.TextCaretMeasurement.LineFontResolver

/** The columns of a read-mode table on a cell grid: the widest cell of each, in cells, and each one's alignment. */
final private[layout] case class TableCells(natural: Vector[Int], alignments: Vector[Alignment])

/** A read-mode table row on a cell grid, fitted to its pane: its columns take the widths
  * [[MarkdownTableColumns.fitWidths]] gives them, and a cell too long for its column wraps within it. Screen row `k` of
  * the table row is a visual line of its own holding the `k`-th slice of every cell, at that cell's x, and nothing else
  * of the line; the first also holds the pipes and the line's end. A column belongs to exactly one of the rows, and
  * within each the stops ascend in column and in x, so the rows are placed by their stops rather than read as a run of
  * text ([[MeasuredRow.placedByStops]]).
  */
private[layout] object TableRowWrap:

  /** Where a row's pipes and cells fall: the x of each pipe, and of each cell's first cell with its width. */
  final private case class Placement(pipeXs: Vector[Int], cellLefts: Vector[Int], widths: Vector[Int])

  /** The x of each pipe of table row `line` fitted to `paneCells`, for drawing the table's box. */
  def pipeXs(line: String, natural: Vector[Int], paneCells: Int): Vector[Int] =
    placement(line, natural, paneCells).pipeXs

  def rows(
    line: String,
    resolver: LineFontResolver,
    table: TableCells,
    paneCells: Int,
    maxRows: Int
  ): Vector[MeasuredRow] =
    val cells  = MarkdownTableColumns.cells(line)
    val placed = placement(line, table.natural, paneCells)
    val sliced =
      cells.zipWithIndex.map((cell, index) => slices(line, cell.start, cell.end, placed.widths(index), resolver))
    val count = math.max(1, sliced.map(_.length).maxOption.getOrElse(1))
    val pipeStops =
      MarkdownBlockSpans.pipeColumns(line).zip(placed.pipeXs).map((column, x) => TextCaretStop(column, x.toFloat))
    val indent   = line.takeWhile(_.isWhitespace).length
    val leading  = (0 until indent).map(column => TextCaretStop(column, column.toFloat))
    val endX     = placed.pipeXs.lastOption.fold(indent)(_ + 1)
    val trailing = trailingColumns(line, cells, endX)
    (0 until math.min(count, maxRows)).toVector.map { row =>
      val cellStops = sliced.zipWithIndex.flatMap { (cellSlices, index) =>
        cellSlices.lift(row).toVector.flatMap { slice =>
          val offset = alignmentOffset(table.alignments.lift(index), placed.widths(index), slice.widthCells)
          slice.stops.map(stop => stop.copy(xPx = placed.cellLefts(index) + offset + stop.xPx))
        }
      }
      val own   = if row == 0 then leading ++ pipeStops ++ cellStops ++ trailing else cellStops
      val stops = own.sortBy(_.column).toVector
      rowOf(line, stops, resolver, row == 0)
    }

  private def rowOf(line: String, stops: Vector[TextCaretStop], resolver: LineFontResolver, first: Boolean) =
    val start   = stops.headOption.fold(0)(_.column)
    val end     = if first then line.length else stops.lastOption.fold(start)(_.column + 1)
    val landing = stops.filterNot(stop => stop.column < line.length && resolver.isHidden(stop.column))
    val widthPx = stops.lastOption.fold(0.0f)(last => last.xPx + (if last.column < line.length then 1 else 0))
    MeasuredRow
      .fromStops(start, end, line.substring(start, end), widthPx, stops, if landing.nonEmpty then landing else stops)
      .copy(placedByStops = true)

  /** The columns after the last pipe, the line's end among them, set on from `endX`. */
  private def trailingColumns(line: String, cells: Vector[MarkdownTableColumns.Cell], endX: Int) =
    val after = MarkdownBlockSpans.pipeColumns(line).lastOption.fold(line.length)(_ + 1)
    val from  = math.max(after, cells.lastOption.filterNot(_.hasClosingPipe(line)).fold(after)(_.end))
    (from to line.length).map(column => TextCaretStop(column, (endX + column - from).toFloat))

  private def alignmentOffset(alignment: Option[Alignment], width: Int, used: Int): Int =
    alignment match
      case Some(Alignment.Right)  => math.max(0, width - used)
      case Some(Alignment.Center) => math.max(0, width - used) / 2
      case _                      => 0

  private def placement(line: String, natural: Vector[Int], paneCells: Int): Placement =
    val cells     = MarkdownTableColumns.cells(line)
    val pipes     = MarkdownBlockSpans.pipeColumns(line)
    val indent    = line.takeWhile(_.isWhitespace).length
    val leading   = pipes.headOption.contains(indent)
    val available = paneCells - indent - pipes.length
    val fitted    = MarkdownTableColumns.fitWidths(natural, available).widths
    val widths    = cells.indices.map(index => fitted.lift(index).getOrElse(0)).toVector
    val firstLeft = indent + (if leading then 1 else 0)
    val (_, lefts, closing) =
      cells.zip(widths).foldLeft((firstLeft, Vector.empty[Int], Vector.empty[Int])) {
        case ((left, lefts, closing), (cell, width)) =>
          (left + width + 1, lefts :+ left, if cell.hasClosingPipe(line) then closing :+ (left + width) else closing)
      }
    Placement(if leading then indent +: closing else closing, lefts, widths)

  /** One wrapped slice of a cell: its columns' stops, x from the slice's own left edge, and the cells it fills. */
  final private case class Slice(stops: Vector[TextCaretStop], widthCells: Int)

  /** The cell `[start, end)` of `line` wrapped within `width` cells: at the last space that fits, or inside a word too
    * long for the column. The cell's leading space is its padding, so every slice is set in after it, the first holding
    * its columns. A hidden column takes no cell, and a space that would overflow the slice ends it, taking none either.
    * A cell always has at least one slice, an empty one for an empty cell.
    */
  private def slices(line: String, start: Int, end: Int, width: Int, resolver: LineFontResolver): Vector[Slice] =
    def cellsOf(column: Int): Int = if resolver.isHidden(column) then 0 else 1
    val padding = math.min((start until end).takeWhile(line.charAt(_) == ' ').length, math.max(0, width - 1))
    val leading = (0 until padding).map(index => TextCaretStop(start + index, index.toFloat)).toVector
    val content = width - padding

    @annotation.tailrec
    def wrap(from: Int, acc: Vector[Slice]): Vector[Slice] =
      if from >= end then if acc.isEmpty then Vector(Slice(Vector.empty, padding)) else acc
      else
        val (until, slice) = sliceFrom(from)
        wrap(until, acc :+ slice)

    def sliceFrom(from: Int): (Int, Slice) =
      @annotation.tailrec
      def take(column: Int, used: Int, lastBreak: Int): Int =
        if column >= end then end
        else
          val wide = cellsOf(column)
          if used + wide <= content || used == 0 then
            take(column + 1, used + wide, if line.charAt(column) == ' ' then column + 1 else lastBreak)
          else if line.charAt(column) == ' ' then column + 1
          else if lastBreak > from then lastBreak
          else column

      val until = math.max(from + 1, take(from, 0, from))
      val (stops, used) = (from until until).foldLeft((Vector.empty[TextCaretStop], 0)) {
        case ((acc, x), column) =>
          val wide = if x + cellsOf(column) > content then 0 else cellsOf(column)
          (acc :+ TextCaretStop(column, (padding + x).toFloat), x + wide)
      }
      (until, Slice(stops, padding + used))

    wrap(start + padding, Vector.empty) match
      case first +: rest => first.copy(stops = leading ++ first.stops) +: rest
      case none          => none
