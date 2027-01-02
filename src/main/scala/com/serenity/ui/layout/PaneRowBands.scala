package com.serenity.ui.layout

import scala.annotation.tailrec

import com.serenity.state.models.{Buffer, RowStacking, TextVisualLine}
import com.serenity.ui.renderer.FontSpec

/** The room each visual row of a row-mode pane takes as the painter stacks it (`TextRowMetrics`): the space a heading
  * gives it above and below, plus its text box -- the row's measured height and what its paragraph reserves below it,
  * or one grid row on a cell grid. The pane's first row is drawn without its space above
  * (`HeadingSpacingLayout.droppingLeadingSpace`).
  *
  * Placing a viewport against the caret walks these bands, so a caret held a given distance from the pane's top is
  * painted that distance from it, however tall the rows between are. Counting rows instead put a "centred" caret near
  * the bottom of a pane of headings (#2570).
  */
final class PaneRowBands private (
    lineCount: Int,
    rowsOf: Int => Vector[TextVisualLine],
    measuredLayout: Boolean,
    val lineHeightPx: Int
):
  import PaneRowBands.Row

  def textBoxPx(row: Row): Int = textBox(rowsOf(row.line).lift(row.row))

  /** The top that leaves `abovePx` of rows between the pane's top and the top of `caret`'s text box, as near as whole
    * rows allow without exceeding it; the document's first row once there is not that much above the caret.
    */
  def topAbove(caret: Row, abovePx: Int): Row = topWithin(tops(caret), caret, abovePx)

  /** [[topAbove]] read off a walk of [[tops]] already under way, so several limits share one walk. */
  def topWithin(walk: LazyList[(Row, Int)], caret: Row, abovePx: Int): Row =
    walk.takeWhile(_._2 <= math.max(0, abovePx)).lastOption.fold(caret)(_._1)

  /** The top that paints `caret` on grid row `targetRow` of the pane, or the nearest row to it whole rows allow: a
    * heading's space can make the next row up a long step. The painter puts a caret on the grid row its text box's top
    * falls in.
    */
  def topPainting(caret: Row, gridRowPx: Int, targetRow: Int): Row =
    topPainting(tops(caret), caret, gridRowPx, targetRow)

  /** [[topPainting]] read off a walk of [[tops]] already under way, as [[topWithin]] reads a limit, so rows another
    * limit has measured are not measured again.
    */
  def topPainting(walk: LazyList[(Row, Int)], caret: Row, gridRowPx: Int, targetRow: Int): Row =
    val rowPx               = math.max(1, gridRowPx)
    val targetPx            = targetRow * rowPx + rowPx / 2
    val (reachable, beyond) = walk.span((_, textTopPx) => textTopPx < (targetRow + 1) * rowPx)
    (reachable ++ beyond.take(1))
      .minByOption((_, textTopPx) => (math.abs(textTopPx / rowPx - targetRow), math.abs(textTopPx - targetPx)))
      .fold(caret)(_._1)

  /** Every top from `caret` itself upward, each with how far below the pane's top it paints `caret`'s text box. Lazy
    * and memoised: a caller reading several limits off one walk places each row once.
    */
  def tops(caret: Row): LazyList[(Row, Int)] =
    // A top moving up a row draws its own space above, and the row above it becomes the one whose space is dropped.
    def from(line: Int, rows: Vector[TextVisualLine], index: Int, textTopPx: Int): LazyList[(Row, Int)] =
      val earlier =
        if index > 0 then Some((line, rows, index - 1))
        else if line <= 0 then None
        else
          val above = rowsOf(line - 1)
          Some((line - 1, above, math.max(0, above.length - 1)))
      (Row(line, index), textTopPx) #:: earlier.fold(LazyList.empty) { (earlierLine, earlierRows, earlierIndex) =>
        val earlierRow = earlierRows.lift(earlierIndex)
        from(
          earlierLine,
          earlierRows,
          earlierIndex,
          textTopPx + spaceBefore(rows.lift(index)) + textBox(earlierRow) + spaceAfter(earlierRow)
        )
      }
    from(caret.line, rowsOf(caret.line), caret.row, 0)

  /** The pixels of rows from just below `caret`'s text box to the end of the document, counted no further than
    * `limitPx`.
    */
  def belowPx(caret: Row, limitPx: Int): Int =
    @tailrec def walk(line: Int, rows: Vector[TextVisualLine], index: Int, total: Int): Int =
      if total >= limitPx then limitPx
      else
        val later =
          if index + 1 < rows.length then Some((line, rows, index + 1))
          else if line + 1 >= lineCount then None
          else Some((line + 1, rowsOf(line + 1), 0))
        later match
          case None => total
          case Some((laterLine, laterRows, laterIndex)) =>
            val row = laterRows.lift(laterIndex)
            walk(laterLine, laterRows, laterIndex, total + spaceBefore(row) + textBox(row) + spaceAfter(row))
    val rows = rowsOf(caret.line)
    walk(caret.line, rows, caret.row, spaceAfter(rows.lift(caret.row)))

  /** The placed rows of `line`, as the painter wraps them. */
  private[serenity] def rowsIn(line: Int): Vector[TextVisualLine] = rowsOf(line)

  val stacking: RowStacking = RowStacking(lineHeightPx, measuredLayout)

  private def textBox(row: Option[TextVisualLine]): Int = row.fold(lineHeightPx)(stacking.textBoxPx)

  private def spaceBefore(row: Option[TextVisualLine]): Int = row.fold(0)(_.spaceBeforePx)

  private def spaceAfter(row: Option[TextVisualLine]): Int = row.fold(0)(_.spaceAfterPx)

object PaneRowBands:

  /** A visual row: the `row`th row of buffer line `line`. Ordered as the rows are stacked. */
  final case class Row(line: Int, row: Int)

  object Row:
    given Ordering[Row] = Ordering.by(row => (row.line, row.row))

  /** Lines `fromLine` until `fromLine + count` that a placement will reach, read from the rope in one pass rather than
    * one lookup per line. A range past the document, or before its start, holds only the lines that exist.
    */
  final case class ReadAhead(fromLine: Int, count: Int):
    def first: Int                 = math.max(0, fromLine)
    def covers(line: Int): Boolean = count > 0 && line >= first && line < fromLine + count

  object ReadAhead:
    val None: ReadAhead = ReadAhead(0, 0)

  /** A line whose text the caller has already read from the rope, so its rows are placed from that text. */
  final case class HeldLine(line: Int, text: String)

  def forBuffer(
    buffer: Buffer,
    wrapWidthPx: Int,
    font: FontSpec,
    cellMetricsOverride: Option[CellMetrics],
    forceCellLayout: Boolean,
    wordWrapEnabled: Boolean,
    richText: RichTextContext,
    wrapCache: WrappedLineCache,
    readAhead: ReadAhead = ReadAhead.None,
    heldLine: Option[HeldLine] = None
  ): PaneRowBands =
    val memos             = wrapCache.layoutMemos
    val cellMetrics       = cellMetricsOverride.getOrElse(TextLayoutSnapshot.cellMetricsOf(font, memos))
    val measuredLayout    = LineLayout.measuredLayoutFor(font, forceCellLayout, richText, memos)
    val (lineHeightPx, _) = TextLayoutSnapshot.snapshotLineMetrics(font, measuredLayout, cellMetrics, memos)
    val content           = buffer.document.content
    lazy val held: Vector[String] =
      content
        .linesIteratorFrom(readAhead.first)
        .take(readAhead.fromLine + readAhead.count - readAhead.first)
        .map(_._2)
        .toVector
    def rowsOf(line: Int): Vector[TextVisualLine] =
      val text = heldLine.filter(_.line == line).map(_.text).getOrElse {
        if readAhead.covers(line) then held.lift(line - readAhead.first).getOrElse("")
        else content.getLine(line).getOrElse("")
      }
      if wordWrapEnabled then
        LineLayout.placedWrappedLine(
          line,
          text,
          math.max(1, wrapWidthPx),
          font,
          measuredLayout,
          cellMetrics,
          Int.MaxValue,
          richText,
          wrapCache
        )
      else
        LineLayout.unwrappedLine(
          line,
          text,
          buffer.viewport,
          math.max(1, wrapWidthPx),
          font,
          measuredLayout,
          cellMetrics,
          richText,
          wrapCache
        )
    PaneRowBands(content.lineCount, rowsOf, measuredLayout, lineHeightPx)
