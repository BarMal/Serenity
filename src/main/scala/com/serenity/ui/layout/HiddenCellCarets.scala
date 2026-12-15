package com.serenity.ui.layout

import com.serenity.ui.layout.TextCaretMeasurement.LineFontResolver

/** Caret stops and wrapping on a cell grid for a line whose resolver hides columns or pads table cells: a hidden column
  * takes no cell, and a padded one takes its padding's cells after its own.
  */
private[layout] object HiddenCellCarets:

  /** Caret stops on a cell grid where a hidden column takes no cell, so its stop is the next visible column's, and a
    * padded table column takes its padding's cells after its own. The text's first character is buffer column
    * `absoluteStartColumn`.
    */
  def caretXs(
    text: String,
    charWidth: Float,
    resolver: LineFontResolver,
    displayWidthAware: Boolean,
    absoluteStartColumn: Int
  ): IArray[Float] =
    val stops = new Array[Float](text.length + 1)
    @annotation.tailrec
    def loop(index: Int, cells: Int): Unit =
      if index >= text.length then stops(index) = cells * charWidth
      else
        val end = cellClusterEnd(text, index, displayWidthAware)
        val advanced =
          cells + cellsOf(text, index, end, cells, absoluteStartColumn + index, resolver, displayWidthAware)
        stops(index) = cells * charWidth
        java.util.Arrays.fill(stops, index + 1, end, advanced * charWidth)
        loop(end, advanced)

    loop(0, 0)
    IArray.unsafeFromArray(stops)

  /** [[TextCaretMeasurement.fittingUniformSegmentLength]] and [[TextCaretMeasurement.fittingDisplayWidthSegmentLength]]
    * for a line with hidden columns, which take no cell. Index `i` of `line` is buffer column `columnOffset + i`. At
    * least one cluster always fits.
    */
  def fittingSegmentLength(
    line: String,
    from: Int,
    panelWidthPx: Int,
    charWidth: Int,
    resolver: LineFontResolver,
    displayWidthAware: Boolean,
    columnOffset: Int
  ): Int =
    val cellsAvailable = panelWidthPx / charWidth
    @annotation.tailrec
    def loop(index: Int, usedCells: Int): Int =
      if index >= line.length then index
      else
        val end     = cellClusterEnd(line, index, displayWidthAware)
        val advance = cellsOf(line, index, end, usedCells, columnOffset + index, resolver, displayWidthAware)
        if usedCells + advance > cellsAvailable then index else loop(end, usedCells + advance)

    val fitted = loop(from, 0) - from
    if fitted > 0 then fitted else cellClusterEnd(line, from, displayWidthAware) - from

  private def cellsOf(
    text: String,
    from: Int,
    until: Int,
    cells: Int,
    column: Int,
    resolver: LineFontResolver,
    displayWidthAware: Boolean
  ): Int =
    if resolver.isHidden(column) then 0
    else
      cellAdvance(text, from, until, cells, resolver.tabSize, displayWidthAware) +
        math.round(resolver.extraAdvances.getOrElse(column, 0.0f))

  private def cellClusterEnd(text: String, index: Int, displayWidthAware: Boolean): Int =
    if displayWidthAware then CharWidth.clusterEnd(text, index) else index + 1

  private def cellAdvance(text: String, from: Int, until: Int, cells: Int, tabSize: Int, displayWidthAware: Boolean) =
    if displayWidthAware then TextCaretMeasurement.clusterAdvance(text, from, until, cells, tabSize)
    else if text.charAt(from) == '\t' then TabStops.cellsAt(cells, tabSize)
    else 1
