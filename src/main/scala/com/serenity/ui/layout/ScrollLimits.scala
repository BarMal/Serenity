package com.serenity.ui.layout

/** The last place a pane can rest after scrolling: the line, and the visual row within it, that sit at the top of a
  * screen whose bottom is the end of the document.
  */
final case class ScrollLimit(line: Int, row: Int):

  /** `(line, row)` itself, or this limit when it lies below it. */
  def clamp(line: Int, row: Int): (Int, Int) =
    if line > this.line || (line == this.line && row > this.row) then (this.line, this.row) else (line, row)

/** How far a pane scrolls, in any unit its lines are counted in: rows of the pane's own font, or the pixels a
  * word-wrapped pane's rows paint to, whose last screen [[PaneHeights.lastScreen]] reads to the row.
  */
object ScrollLimits:

  /** The whole rows of `rowHeightPx` in a pane `paneHeightPx` tall, at least one. */
  def rowsThatFit(paneHeightPx: Int, rowHeightPx: Int): Int =
    math.max(1, paneHeightPx / math.max(1, rowHeightPx))

  /** The last resting place of a pane that fits `rowsThatFit` rows: the final screen of a document of `rows`. */
  def last(rows: VisualRowCounts, rowsThatFit: Int): ScrollLimit =
    val (line, row) = rows.rowAbove(rows.lineCount, rowsThatFit)
    ScrollLimit(line, row)
