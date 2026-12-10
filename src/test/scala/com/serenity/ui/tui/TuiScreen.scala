package com.serenity.ui.tui

import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.TextStyle

/** One rendered frame as the terminal received it: the cell grid, the caret, the terminal-side modes, and the bytes
  * this particular render wrote. Snapshots are immutable, so a spec can hold the screen from before an interaction and
  * compare it against the screen after -- which is how "only the status bar changed" becomes an assertion rather than a
  * hope.
  */
final case class TuiScreen(terminal: TerminalEmulator, emitted: String):

  export terminal.{
    bracketedPasteEnabled,
    cellAt,
    cursor,
    find,
    focusReportingEnabled,
    frame,
    height,
    inAlternateScreen,
    mouseTrackingEnabled,
    render,
    rowText,
    rows,
    rowsContaining,
    width
  }

  /** The whole grid as one newline-joined string, for a coarse `should include` when the exact row does not matter. */
  def text: String = rows.mkString("\n")

  /** Only the rows with something on them, paired with their row index -- the readable form of a mostly-empty screen.
    */
  def paintedRows: List[(Int, String)] =
    rows.zipWithIndex.collect { case (line, row) if line.strip().nonEmpty => (row, line.stripTrailing()) }.toList

  def containsText(value: String): Boolean = rows.exists(_.contains(value))

  /** The chrome rows the editor always draws: the buffer header across the top, the status bar along the bottom. */
  def titleBar: String  = rowText(0)
  def statusBar: String = rowText(height - 1)

  /** The editor body: everything between the two chrome rows, which is where document content and the gutter live. */
  def bodyRows: Vector[String] = rows.slice(1, height - 1)

  def rowOf(value: String): Option[Int] = terminal.rowsContaining(value).headOption

  /** Where the terminal's own cursor sits, as `(column, row)`. */
  def caret: (Int, Int) = (cursor.col, cursor.row)

  def caretVisible: Boolean = cursor.visible

  /** A vertical slice, one character per row -- the readable way to assert on the gutter or a pane divider. */
  def column(col: Int): String = (0 until height).map(row => cellAt(col, row).text).mkString

  def foregroundAt(col: Int, row: Int): RenderColor = cellAt(col, row).fg
  def backgroundAt(col: Int, row: Int): RenderColor = cellAt(col, row).bg
  def styleAt(col: Int, row: Int): TextStyle        = cellAt(col, row).style
  def textAt(col: Int, row: Int, length: Int): String =
    (col until math.min(col + length, width)).map(x => cellAt(x, row).text).mkString

  /** Every cell that *looks* different from `previous`.
    *
    * A blank cell's foreground colour and text style are invisible -- nothing is drawn in that colour -- so two spaces
    * over the same background are the same cell to a reader, whatever attributes the app happened to leave behind.
    * Comparing them strictly would report the whole screen as changed after any repaint that merely re-established the
    * theme's foreground on empty space, which says nothing about what the user sees. Use [[changedCellsExactly]] when
    * the attributes themselves are the point.
    */
  def changedCells(previous: TuiScreen): Set[(Int, Int)] =
    changedCellsBy(previous, TuiScreen.looksTheSame)

  /** Every cell differing in any attribute at all, invisible ones included -- the strict counterpart to
    * [[changedCells]], for assertions about what was actually written rather than what can be seen.
    */
  def changedCellsExactly(previous: TuiScreen): Set[(Int, Int)] =
    changedCellsBy(previous, _ == _)

  private def changedCellsBy(previous: TuiScreen, same: (TerminalCell, TerminalCell) => Boolean): Set[(Int, Int)] =
    val cells =
      for
        row <- 0 until math.min(height, previous.height)
        col <- 0 until math.min(width, previous.width)
        if !same(cellAt(col, row), previous.cellAt(col, row))
      yield (col, row)
    cells.toSet

  def changedRows(previous: TuiScreen): Set[Int] = changedCells(previous).map(_._2)

  /** The distinct background colours in use, most-used first -- a cheap way to assert that a highlight, selection or
    * overlay actually painted something distinguishable rather than blending into the body.
    */
  def backgroundHistogram: List[(RenderColor, Int)] =
    val counts =
      for
        row <- 0 until height
        col <- 0 until width
      yield cellAt(col, row).bg
    counts.groupBy(identity).view.mapValues(_.size).toList.sortBy(-_._2)

end TuiScreen

object TuiScreen:

  /** Whether two cells are indistinguishable on screen: same glyph over the same background, and -- only when there is
    * a glyph to colour -- the same foreground and style.
    */
  private def looksTheSame(left: TerminalCell, right: TerminalCell): Boolean =
    val sameGround = left.codePoint == right.codePoint && left.span == right.span && left.bg == right.bg
    val blank      = left.text.isBlank
    sameGround && (blank || (left.fg == right.fg && left.style == right.style))
