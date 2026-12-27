package com.serenity.ui.layout

import scala.annotation.tailrec

import com.serenity.richtext.ParagraphRole
import com.serenity.state.models.TextVisualLine

/** Column-mode paging by pixels. A column is as tall as `visibleLines` base lines, but its rows are not all one line
  * high: headings are larger and have room around them, a drop cap reserves its glyph's height, a raised letter grows
  * its row. So a column takes rows while they stack to no more than it is tall, and where a column starts is a function
  * of the document and its layout alone.
  *
  * Where a pixel rule would otherwise leave a choice: a column always takes at least one row (a row taller than the
  * whole column stands alone and is clipped, rather than leaving a column empty); a column opens and closes flush, so
  * the room above its first row and below its last is dropped; a drop cap's glyph is not split between columns unless
  * it alone is taller than one; and a heading is kept with what follows it: when a column closes right after a run of
  * headings, the run moves to the next column, unless the run is all the column holds.
  */
object ColumnPaging:

  /** The first row of a column: row `row` of the wrapped logical line `line`. */
  final case class ColumnStart(line: Int, row: Int):
    def isAfter(other: ColumnStart): Boolean = line > other.line || (line == other.line && row > other.row)

  object ColumnStart:
    val Origin: ColumnStart = ColumnStart(0, 0)

  /** The pixels a column is filled against: the pane gives a column `visibleLines` rows of its cell grid, which is
    * `columnHeightPx`, however tall the rows the font measures to are. A row is never counted shorter than a base line,
    * so a column holds at most `rowsPerColumn` rows however short its rows measure.
    */
  final case class Frame(columnHeightPx: Int, lineHeightPx: Int, measuredLayout: Boolean):

    def rowsPerColumn: Int = math.max(1, columnHeightPx / math.max(1, lineHeightPx))

    /** Where a row's text and its caret are, which is what a cell grid fixes at one line. */
    def textBoxPx(row: TextVisualLine): Int =
      if measuredLayout then math.max(lineHeightPx, row.heightPx) else lineHeightPx

    /** The room a row stacks to: its text box, what its paragraph reserves below it and a heading's space. */
    def bandPx(row: TextVisualLine): Int =
      row.spaceBeforePx + textBoxPx(row) + (if measuredLayout then row.reservedBelowPx else 0) + row.spaceAfterPx

  /** Rows a drop cap paragraph may wrap beyond those a page can show, so a glyph's span is whole when it is read. */
  private[layout] val GlyphSpanMarginRows = 32

  /** The row after the last of the rows the glyph drawn from `home` covers. */
  private[layout] def glyphSpanEnd(rows: Vector[TextVisualLine], home: Int, frame: Frame): Int =
    val glyphBottomPx = rows(home).dropCapHeightPx
    @tailrec def end(index: Int, topPx: Int): Int =
      if topPx >= glyphBottomPx || index >= rows.length || rows(index).bufferLine != rows(home).bufferLine then index
      else end(index + 1, topPx + (if rows(index).heightPx > 0 then rows(index).heightPx else frame.lineHeightPx))
    end(home, 0)

  /** What `rows(index)` takes to be placed in a column that already holds something: itself, or for a drop cap's home
    * row the whole span of its glyph; either way without the room below the last row, which a column drops.
    */
  private[layout] def pixelsToPlace(rows: Vector[TextVisualLine], index: Int, frame: Frame): Int =
    if rows(index).dropCapHeightPx > 0 then
      val end = glyphSpanEnd(rows, index, frame)
      (index until end).map(row => frame.bandPx(rows(row))).sum - rows(end - 1).spaceAfterPx
    else frame.bandPx(rows(index)) - rows(index).spaceAfterPx

  /** Whether a column holding `usedPx` must close before `rows(index)`. An empty column never does. */
  private[layout] def closesBefore(rows: Vector[TextVisualLine], index: Int, usedPx: Int, frame: Frame): Boolean =
    usedPx > 0 && usedPx + pixelsToPlace(rows, index, frame) > frame.columnHeightPx

  private[layout] def taken(row: TextVisualLine, usedPx: Int, frame: Frame): Int =
    if usedPx == 0 then frame.bandPx(row) - row.spaceBeforePx else frame.bandPx(row)

  /** Where a column that must close is cut: before the run of heading rows that ends it, so the run goes on to the next
    * column. A column that does not end on a heading is cut at its end, and so is one of nothing but headings, since
    * moving those would only put them at the top of the next column to be cut again.
    */
  private[layout] def closingCut(column: Vector[TextVisualLine], isHeading: TextVisualLine => Boolean): Int =
    val runStart = column.lastIndexWhere(row => !isHeading(row)) + 1
    if runStart == 0 then column.length else runStart

  private[layout] def flush(column: Vector[TextVisualLine]): Vector[TextVisualLine] =
    val opened = HeadingSpacingLayout.droppingLeadingSpace(column)
    opened.lastOption match
      case Some(last) if last.spaceAfterPx != 0 => opened.updated(opened.length - 1, last.copy(spaceAfterPx = 0))
      case _                                    => opened

  final private[layout] case class Fill(
      done: Vector[Vector[TextVisualLine]],
      opened: Vector[Vector[TextVisualLine]],
      current: Vector[TextVisualLine],
      usedPx: Int,
      placed: Int,
      full: Boolean,
      boundaries: Vector[Resume],
      lineStarts: Vector[LineStart]
  )

  /** Where filling stood just after a column closed: about to read row `row` of line `line`, with `carried` (the
    * heading rows the closed column passed on) already in the next column. Filling resumed here reads exactly what it
    * read before, so the columns it closed are the ones a fill from the page's start closes.
    */
  final case class Resume(line: Int, row: Int, carried: Vector[TextVisualLine], carriedPx: Int, placed: Int)

  /** Where filling stood as it came to row `row` of line `line`: `done` columns closed, and the first `open` of the
    * open column's rows in it.
    */
  final case class LineStart(
      line: Int,
      row: Int,
      done: Int,
      open: Int,
      usedPx: Int,
      placed: Int,
      boundaries: Int
  )

  /** A page of `columnCount` columns from `start`, and where filling stood as each of its full columns closed and as it
    * came to each line. `columns` are `filled`, opened and closed flush; `opened` holds each column's rows as filling
    * held them while it was open, with the heading rows a closing passed on still in it.
    */
  final case class Page(
      start: ColumnStart,
      columnCount: Int,
      filled: Vector[Vector[TextVisualLine]],
      opened: Vector[Vector[TextVisualLine]],
      boundaries: Vector[Resume],
      lineStarts: Vector[LineStart]
  ):
    val columns: Vector[Vector[TextVisualLine]] = filled.map(flush)

    /** The open column's rows as filling held them at `lineStart`. */
    def openAt(lineStart: LineStart): Vector[TextVisualLine] =
      opened.lift(lineStart.done).fold(Vector.empty)(_.take(lineStart.open))

  /** The lines an edit changed: from `line` on, or with `lineOnly` that line alone, its text changed and every other
    * line laying out as it did. `line` at `Int.MaxValue` means nothing changed.
    */
  final case class Dirty(line: Int, lineOnly: Boolean)

  final private[layout] case class Open(line: Int, row: Int, rows: Vector[TextVisualLine]):
    def start: ColumnStart = ColumnStart(line, row)

/** The columns of one buffer at one layout: where each starts, and the rows each holds. `place(line, maxRows)` gives
  * the placed rows of a logical line, the first `maxRows` of them at most; `heightIndex` builds, from a line's pixel
  * total, the index that lets whole lines that fit be skipped without being read.
  *
  * Both questions -- where the next column starts, and which rows a column holds -- are answered by the same
  * [[ColumnPaging]] rule, so painting a page and anchoring the viewport to it cannot disagree.
  */
final class ColumnPager(
    val richText: RichTextContext,
    lineCount: Int,
    frame: ColumnPaging.Frame,
    heightIndex: (Int => Int) => VisualRowCounts,
    place: (Int, Int) => Vector[TextVisualLine]
):
  import ColumnPaging.*

  private val heights =
    heightIndex(line => math.max(1, place(line, Int.MaxValue).iterator.map(frame.bandPx).sum))

  /** The start of the column after the one that starts at `start`; `None` when the document ends in that column. */
  def nextStart(start: ColumnStart): Option[ColumnStart] =
    if lineCount <= 0 then None else advance(open(start)).map(_.start)

  /** Every column start from the document's first, through the column that holds `target`. */
  def startsThrough(target: ColumnStart): Vector[ColumnStart] =
    if lineCount <= 0 then Vector(ColumnStart.Origin)
    else
      @tailrec def walk(current: Open, acc: Vector[ColumnStart]): Vector[ColumnStart] =
        advance(current) match
          case Some(next) if !next.start.isAfter(target) => walk(next, acc :+ next.start)
          case _                                         => acc
      val first = open(ColumnStart.Origin)
      walk(first, Vector(first.start))

  /** The rows of the `columnCount` columns from `start`; the last holds fewer when the document ends first. */
  def fill(start: ColumnStart, columnCount: Int): Vector[Vector[TextVisualLine]] = page(start, columnCount).columns

  /** [[fill]], with where filling stood as each column closed. */
  def page(start: ColumnStart, columnCount: Int): Page =
    val wanted = math.max(1, columnCount)
    pageFrom(
      start,
      wanted,
      math.max(0, start.line),
      math.max(0, start.row),
      Fill(Vector.empty, Vector.empty, Vector.empty, 0, 0, false, Vector.empty, Vector.empty)
    )

  /** `previous` laid out again for this document, whose lines before `dirty.line` are the ones `previous` was laid out
    * from, in text and in how their paragraphs lay out. Filling resumes where it stood as it came to the last of the
    * page's lines no later than `dirty.line`. When the edit changed that line alone, and its rows leave filling where
    * it stood as it came to the next line, the rest of `previous` is what filling would lay out again, so it is kept.
    */
  def repage(previous: Page, dirty: Dirty): Page =
    if dirty.line == Int.MaxValue then previous
    else
      val wanted = math.max(1, previous.columnCount)
      previous.lineStarts.takeWhile(_.line <= dirty.line).lastOption.fold(page(previous.start, previous.columnCount)) {
        resume =>
          val resumed = Fill(
            previous.filled.take(resume.done),
            previous.opened.take(resume.done),
            previous.openAt(resume),
            resume.usedPx,
            resume.placed,
            false,
            previous.boundaries.take(resume.boundaries),
            previous.lineStarts.takeWhile(_.line < resume.line)
          )
          val rejoin =
            if dirty.lineOnly && !isHeadingLine(dirty.line) then
              previous.lineStarts.find(_.line == dirty.line + 1).map(Rejoin(previous, _))
            else None
          pageFrom(previous.start, wanted, resume.line, resume.row, resumed, rejoin)
      }

  /** This pager with `counting` told the line of every placement, for a spec to count what laying out reads. */
  private[layout] def countingPlacements(counting: Int => Unit): ColumnPager =
    ColumnPager(
      richText,
      lineCount,
      frame,
      heightIndex,
      (line, maxRows) =>
        counting(line)
        place(line, maxRows)
    )

  /** The rest of `previous` from `at`, which filling rejoins when it comes to `at`'s line standing where it stood. */
  final private case class Rejoin(previous: Page, at: LineStart):

    def joins(line: Int, row: Int, state: Fill): Boolean =
      line == at.line && row == at.row && state.done.size == at.done && state.usedPx == at.usedPx &&
        state.placed == at.placed && state.current.length == at.open

    /** `state` finished with the rest of `previous`: the open column's rows after the first `at.open`, with its earlier
      * rows as `state` holds them, the columns after it, and where filling stood further on.
      */
    def rest(state: Fill): Fill =
      val reopened = (rows: Vector[TextVisualLine]) => state.current ++ rows.drop(at.open)
      Fill(
        state.done ++ previous.filled.lift(at.done).map(reopened) ++ previous.filled.drop(at.done + 1),
        state.opened ++ previous.opened.lift(at.done).map(reopened) ++ previous.opened.drop(at.done + 1),
        Vector.empty,
        state.usedPx,
        state.placed,
        true,
        state.boundaries ++ previous.boundaries.drop(at.boundaries),
        state.lineStarts ++ previous.lineStarts.dropWhile(_.line < at.line)
      )

  private def pageFrom(
    start: ColumnStart,
    wanted: Int,
    line: Int,
    row: Int,
    state: Fill,
    rejoin: Option[Rejoin] = None
  ): Page =
    val slots = frame.rowsPerColumn * wanted

    @tailrec def consume(line: Int, rows: Vector[TextVisualLine], index: Int, state: Fill): Fill =
      if state.full || index >= rows.length then state
      else if closesBefore(rows, index, state.usedPx, frame) then
        val (kept, carried) = state.current.splitAt(closingCut(state.current, isHeading))
        val done            = state.done :+ kept
        val opened          = state.opened :+ state.current
        val carriedPx       = carried.foldLeft(0)((usedPx, row) => usedPx + taken(row, usedPx, frame))
        val full            = done.size >= wanted
        val boundaries =
          if full then state.boundaries else state.boundaries :+ Resume(line, index, carried, carriedPx, state.placed)
        consume(
          line,
          rows,
          index,
          Fill(done, opened, carried, carriedPx, state.placed, full, boundaries, state.lineStarts)
        )
      else
        val row = rows(index)
        consume(
          line,
          rows,
          index + 1,
          state.copy(
            current = state.current :+ row,
            usedPx = state.usedPx + taken(row, state.usedPx, frame),
            placed = state.placed + 1
          )
        )

    @tailrec def lines(line: Int, row: Int, state: Fill): Fill =
      if state.full || line >= lineCount then state
      else
        rejoin.filter(_.joins(line, row, state)) match
          case Some(joined) => joined.rest(state)
          case None =>
            val arrived = state.copy(lineStarts =
              state.lineStarts :+ LineStart(
                line,
                row,
                state.done.size,
                state.current.length,
                state.usedPx,
                state.placed,
                state.boundaries.size
              )
            )
            val rows = place(line, row + (slots - state.placed) + 1 + GlyphSpanMarginRows)
            if row >= rows.length then lines(line + 1, row - rows.length, arrived)
            else lines(line + 1, 0, consume(line, rows, row, arrived))

    val end    = lines(line, row, state)
    val closed = end.full || end.current.isEmpty
    val filled = if closed then end.done else end.done :+ end.current
    val opened = if closed then end.opened else end.opened :+ end.current
    Page(start, wanted, filled, opened, end.boundaries, end.lineStarts)

  private def isHeadingLine(line: Int): Boolean =
    richText.layoutRole(line) match
      case ParagraphRole.Heading(_) => true
      case _                        => false

  private def isHeading(row: TextVisualLine): Boolean = isHeadingLine(row.bufferLine)

  /** Where the run of headings that ends just before `closing` begins, never reaching back to `columnStart`: `closing`
    * itself when no heading precedes it in the column.
    */
  private def headingRunStart(columnStart: ColumnStart, closing: ColumnStart): ColumnStart =
    @tailrec def back(current: ColumnStart): ColumnStart =
      val earlier =
        if current.row > 0 && isHeadingLine(current.line) then Some(ColumnStart(current.line, 0))
        else if current.row == 0 && current.line > 0 && isHeadingLine(current.line - 1) then
          Some(ColumnStart(current.line - 1, 0))
        else None
      earlier match
        case Some(start) if start.isAfter(columnStart) => back(start)
        case Some(_)                                   => columnStart
        case None                                      => current
    back(closing)

  /** `start` with a row past its line's last carried into the lines after it. */
  @tailrec private def open(start: ColumnStart): Open =
    val line = math.max(0, math.min(start.line, lineCount - 1))
    val rows = place(line, Int.MaxValue)
    if start.row >= rows.length && line + 1 < lineCount then open(ColumnStart(line + 1, start.row - rows.length))
    else Open(line, math.max(0, math.min(start.row, rows.length - 1)), rows)

  private def advance(from: Open): Option[Open] =
    @tailrec def closeIndex(rows: Vector[TextVisualLine], index: Int, usedPx: Int): Either[Int, Int] =
      if index >= rows.length then Right(usedPx)
      else if closesBefore(rows, index, usedPx, frame) then Left(index)
      else closeIndex(rows, index + 1, usedPx + taken(rows(index), usedPx, frame))

    @tailrec def scan(line: Int, rows: Vector[TextVisualLine], row: Int, usedPx: Int): Option[Open] =
      closeIndex(rows, row, usedPx) match
        case Left(at) =>
          val closing = ColumnStart(line, at)
          val moved   = headingRunStart(from.start, closing)
          if moved == closing || moved == from.start then Some(Open(line, at, rows))
          else Some(Open(moved.line, moved.row, place(moved.line, Int.MaxValue)))
        case Right(usedAfter) =>
          val next = line + 1
          if next >= lineCount then None
          else
            heights.rowBelow(next, frame.columnHeightPx - usedAfter) match
              case None => None
              case Some((fits, _)) =>
                scan(fits, place(fits, Int.MaxValue), 0, usedAfter + heights.rowsBetween(next, fits))

    scan(from.line, from.rows, from.row, 0)
