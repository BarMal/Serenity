package com.serenity.ui.layout

import java.util.concurrent.ConcurrentHashMap

import com.serenity.markdown.MarkdownBlockLens.TableRow
import com.serenity.markdown.MarkdownTableColumns.Columns
import com.serenity.markdown.{MarkdownBlockSpans, MarkdownInlineView, MarkdownTableColumns, TableColumns}
import com.serenity.rope.Rope
import com.serenity.ui.layout.TextCaretMeasurement.{
  LineFontResolver,
  markdownResolver,
  normalizeCollapsedCarets,
  rawMeasuredCaretXs
}
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.HeadingSettings

/** Measures the cells of Markdown pipe tables so their pipes can be lined up: the width of each column is the widest of
  * its cells in the fonts the rows are painted in, and a row's own padding follows from where its pipes fall.
  */
private[layout] object MarkdownTableMetrics:

  /** The columns of the tables of `content`, each measured when first asked for and then kept. */
  def columnsFor(
    content: Rope,
    font: FontSpec,
    baseIsMonospaced: Boolean,
    measuring: MeasuredBy
  ): TableColumns =
    val measured = new ConcurrentHashMap[Int, Columns]
    table =>
      Some(
        measured.computeIfAbsent(
          table.start,
          _ => columnsOfTable(content, table, font, baseIsMonospaced, measuring)
        )
      )

  private def columnsOfTable(
    content: Rope,
    table: Range.Inclusive,
    font: FontSpec,
    baseIsMonospaced: Boolean,
    measuring: MeasuredBy
  ): Columns =
    columnsOf(table.map(line => content.getLine(line).getOrElse("")).toVector, font, baseIsMonospaced, measuring)

  private def columnsOf(
    rows: Vector[String],
    font: FontSpec,
    mono: Boolean,
    measuring: MeasuredBy
  ): Columns =
    val measured = rows.zipWithIndex.collect {
      case (row, index) if index != 1 =>
        val resolver = hiddenMarkerResolver(row, if index == 0 then TableRow.Header else TableRow.Body, font, mono)
        cellWidths(row, resolver, measuring)
    }
    val count = measured.map(_.length).maxOption.getOrElse(0)
    Columns(
      Vector.tabulate(count)(column => measured.flatMap(_.lift(column)).maxOption.getOrElse(0.0f)),
      MarkdownTableColumns.alignments(rows.lift(1).getOrElse(""))
    )

  private def hiddenMarkerResolver(row: String, role: TableRow, font: FontSpec, mono: Boolean): LineFontResolver =
    markdownResolver(
      font,
      row.length,
      MarkdownBlockSpans.scan(row, role),
      hideMarkers = true,
      baseIsMonospaced = mono,
      headings = HeadingSettings.default
    )

  /** The width of each cell of `line`, from the pipe before it to the pipe after it, as `resolver` measures it. */
  def cellWidths(
    line: String,
    resolver: LineFontResolver,
    measuring: MeasuredBy
  ): Vector[Float] =
    if line.isEmpty then Vector.empty
    else
      val carets = normalizeCollapsedCarets(rawMeasuredCaretXs(line, 0, resolver, measuring), resolver, 0)
      MarkdownTableColumns.cells(line).map(cell => carets(cell.end) - carets(cell.start))

  /** `resolver`, the font resolver of a table row, with each cell padded out to its column. */
  def padded(
    line: String,
    resolver: LineFontResolver,
    columns: Columns,
    measuring: MeasuredBy
  ): LineFontResolver =
    val extra =
      MarkdownTableColumns.extraAdvances(
        line,
        cellWidths(line, resolver, measuring),
        columns,
        resolver.isHidden
      )
    if extra.isEmpty then resolver else resolver.copy(extraAdvances = extra)

  /** [[columnsFor]] on a cell grid: each cell's width is the cells its visible text takes. */
  def cellColumnsFor(content: Rope, font: FontSpec, tabSize: Int): TableColumns =
    val measured = new ConcurrentHashMap[Int, Columns]
    table =>
      Some(
        measured.computeIfAbsent(
          table.start,
          _ =>
            val rows = table.map(line => content.getLine(line).getOrElse("")).toVector
            val widths = rows.zipWithIndex.collect {
              case (row, index) if index != 1 =>
                val role     = if index == 0 then TableRow.Header else TableRow.Body
                val resolver = hiddenMarkerResolver(row, role, font, mono = true).copy(tabSize = tabSize)
                cellWidthsOnCells(row, resolver)
            }
            val count = widths.map(_.length).maxOption.getOrElse(0)
            Columns(
              Vector.tabulate(count)(column => widths.flatMap(_.lift(column)).maxOption.getOrElse(0.0f)),
              MarkdownTableColumns.alignments(rows.lift(1).getOrElse(""))
            )
        )
      )

  /** `resolver`, a table row's on a cell grid, with each cell padded out to its column in whole cells. */
  def paddedOnCells(line: String, resolver: LineFontResolver, columns: Columns): LineFontResolver =
    val extra = MarkdownTableColumns.extraAdvances(
      line,
      cellWidthsOnCells(line, resolver),
      columns,
      resolver.isHidden,
      padding =>
        val before = math.floor(padding / 2).toFloat
        (before, padding - before)
    )
    if extra.isEmpty then resolver else resolver.copy(extraAdvances = extra)

  private def cellWidthsOnCells(line: String, resolver: LineFontResolver): Vector[Float] =
    if line.isEmpty then Vector.empty
    else
      val carets = HiddenCellCarets.caretXs(line, 1.0f, resolver.copy(extraAdvances = Map.empty), true, 0)
      MarkdownTableColumns.cells(line).map(cell => carets(cell.end) - carets(cell.start))

  /** The blank cells a cell grid paints after each padded column of table row `line`, buffer line `lineIndex`. */
  def cellPaddingOn(
    view: MarkdownInlineView,
    lineIndex: Int,
    line: String,
    font: FontSpec,
    tabSize: Int
  ): Map[Int, Int] =
    view.columnsOn(lineIndex).fold(Map.empty[Int, Int]) { columns =>
      val resolver = markdownResolver(
        font,
        line.length,
        view.runsOn(lineIndex, line),
        view.hidesMarkersOn(lineIndex),
        baseIsMonospaced = true,
        headings = HeadingSettings.default
      ).copy(tabSize = tabSize)
      paddedOnCells(line, resolver, columns).extraAdvances.map((column, cells) => column -> math.round(cells))
    }
