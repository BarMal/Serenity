package com.serenity.ui.layout

/** How a scroll position counted in some unit stands against a document's rows: in rows themselves, or in the pixels
  * the rows paint to ([[PaneHeights]]). `rows` of a [[PaneScroll]] count each line in this unit.
  */
trait ScrollPlacement:

  /** The units from the start of `line` to where a pane topped by row `row` of it shows the document from. */
  def offsetOf(line: Int, row: Int): Int

  /** The top that shows the document from `offset` units into `line`: the row there or, `roundUp`, the first row that
    * starts at or below it, which may be the next line's first.
    */
  def topAt(line: Int, offset: Int, roundUp: Boolean): (Int, Int)

  /** The units above the document's first row and below its last that a pane never shows. */
  def leading: Int

  def trailing: Int

  /** One row, which a page leaves of the screen before it for context. */
  def rowUnits: Int

object ScrollPlacement:

  val Rows: ScrollPlacement = new ScrollPlacement:
    def offsetOf(line: Int, row: Int): Int                          = row
    def topAt(line: Int, offset: Int, roundUp: Boolean): (Int, Int) = (line, offset)
    val leading: Int                                                = 0
    val trailing: Int                                               = 0
    val rowUnits: Int                                               = 1

/** One pane's scroll position, with the counts it was measured from so a position picked on the scrollbar can be turned
  * back into the line and row the viewport rests on.
  */
final case class PaneScroll(
    extent: ScrollExtent,
    rows: VisualRowCounts,
    placement: ScrollPlacement = ScrollPlacement.Rows
):

  /** The viewport's `(topLine, topVisualLine)` that shows the document from `firstRow`. The last screen rounds up, so
    * it shows the document's last row whole.
    */
  def viewportTop(firstRow: Int): (Int, Int) =
    val first        = extent.clamped(firstRow)
    val (line, unit) = rows.estimatedLineAtRow(first + placement.leading)
    placement.topAt(line, unit, roundUp = first > 0 && first == extent.lastFirstRow)

object PaneScroll:

  /** Documents up to this many lines are measured whole, so their scrollbar is exact. A longer one counts the lines it
    * has not measured as an estimate each, which keeps the cost of a frame independent of the document's length; the
    * lines on screen are always measured, and every line scrolled past stays so.
    */
  val ExactLineLimit: Int = 2048

  /** `visibleRows` is the screen in `placement`'s unit; `shownLines`, when the unit is not a row, the lines a screen
    * reaches, which are measured whatever else is not.
    */
  def of(
    rows: VisualRowCounts,
    topLine: Int,
    topVisualLine: Int,
    visibleRows: Int,
    placement: ScrollPlacement = ScrollPlacement.Rows,
    shownLines: Option[Int] = None
  ): PaneScroll =
    val lineCount = rows.lineCount
    val reach     = shownLines.getOrElse(visibleRows)
    val (above, total) =
      rows.rowsAboveAndTotal(topLine, (topLine + reach).max(0), exact = lineCount <= ExactLineLimit)
    val offset = if lineCount <= 0 then 0 else placement.offsetOf(topLine, topVisualLine.max(0))
    PaneScroll(
      ScrollExtent(
        firstRow = (above + offset - placement.leading).max(0),
        visibleRows = visibleRows,
        totalRows = (total - placement.leading - placement.trailing).max(0),
        rowUnits = placement.rowUnits
      ),
      rows,
      placement
    )

  /** The scroll of a document the screen alone does not cover, once every one of its lines is measured: measuring the
    * rest is left to whoever holds the [[PendingScroll]]. A document over [[ExactLineLimit]] has its estimate at once.
    */
  def whenCounted(pending: PendingScroll): Option[PaneScroll] =
    import pending.*
    def scroll = of(rows, topLine, topVisualLine, visibleRows, placement, shownLines)
    if rows.lineCount > ExactLineLimit then Some(scroll)
    else
      val reach = shownLines.getOrElse(visibleRows)
      val _     = rows.rowsAboveAndTotal(topLine, (topLine + reach).max(0), exact = false)
      Option.when(rows.allMeasured)(scroll)

/** What a pane's bar was laid out against: the width its text wrapped at and the version of its text. */
final case class ScrollKey(widthPx: Int, version: Long)

/** A pane's scroll that waits for its lines to be measured: it becomes a [[PaneScroll]] once they are. */
final case class PendingScroll(
    rows: VisualRowCounts,
    topLine: Int,
    topVisualLine: Int,
    visibleRows: Int,
    placement: ScrollPlacement = ScrollPlacement.Rows,
    shownLines: Option[Int] = None
):

  def counted: Option[PaneScroll] = PaneScroll.whenCounted(this)
