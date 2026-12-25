package com.serenity.ui.layout

/** Where a pane's visual rows sit. A row's text box is where its glyphs, caret and selection go; its band is the text
  * box plus the blank room a heading's space gives it above and below, and the bands of consecutive rows tile the pane.
  * A pixel in a row's room belongs to that row.
  *
  * On a cell grid, space is whole rows and `rowLineHeightPx` is the pixels in one.
  */
final case class TextRowMetrics(
    contentRect: LayoutRect,
    gridMetrics: CellMetrics,
    rowLineHeightPx: Int,
    usesMeasuredLayout: Boolean,
    // Per-visual-row heights (measured/proportional rich text). Empty means every row is `rowLineHeightPx` tall, which
    // reproduces the old uniform stacking exactly. Entries of 0 also fall back to `rowLineHeightPx`.
    rowHeightsPx: Vector[Int] = Vector.empty,
    // The room above and below each visual row; empty means none, and the rows stack as they always have.
    rowSpaceBeforePx: Vector[Int] = Vector.empty,
    rowSpaceAfterPx: Vector[Int] = Vector.empty,
    // A snapshot's own stack of rows, worked out once for all the metrics built from it. Used only while it was worked
    // out from these very tables, so a `copy` with other rows works out its own.
    rowStack: TextRowMetrics.CarriedRowStack = TextRowMetrics.CarriedRowStack.none
):
  private val contentTopPx: Int =
    gridMetrics.toPixelY(contentRect.y)

  private val stack: TextRowMetrics.RowStack =
    rowStack.stack
      .filter(_.stacks(rowHeightsPx, rowSpaceBeforePx, rowSpaceAfterPx, rowLineHeightPx, usesMeasuredLayout))
      .getOrElse(
        TextRowMetrics.RowStack.of(rowHeightsPx, rowSpaceBeforePx, rowSpaceAfterPx, rowLineHeightPx, usesMeasuredLayout)
      )

  private val hasSpace: Boolean = stack.hasSpace

  /** Whether rows are stacked from their own heights and space rather than at a fixed pitch. */
  private val stacked: Boolean = usesMeasuredLayout || hasSpace

  private val cellRowPx: Int = math.max(1, rowLineHeightPx)

  private val rowCount: Int = math.max(rowHeightsPx.length, math.max(rowSpaceBeforePx.length, rowSpaceAfterPx.length))

  private def heightOf(visualRow: Int): Int =
    val height = TextRowMetrics.entryOr(rowHeightsPx, visualRow, rowLineHeightPx)
    if height > 0 then height else rowLineHeightPx

  private def spaceBefore(visualRow: Int): Int = TextRowMetrics.entryOr(rowSpaceBeforePx, visualRow, 0)

  /** The top of each row's band, from the top of the content (index i = band of row i; last entry = bottom of the final
    * band). Empty when rows are not stacked.
    */
  private[layout] val relativeBandTops: Vector[Int] = stack.relativeBandTops

  private val relativeBottomPx: Int = relativeBandTops.lastOption.getOrElse(0)

  private def rowPitchPx: Int = if usesMeasuredLayout then rowLineHeightPx else cellRowPx

  /** Distance of a row's text box from the top of the content: rows past the table follow the last band at the pitch.
    */
  private def relativeLineTop(visualRow: Int): Int =
    if visualRow < rowCount then relativeBandTops(visualRow) + spaceBefore(visualRow)
    else relativeBottomPx + (visualRow - rowCount) * rowPitchPx

  /** A distance from the top of the content as a surface pixel row; on a cell grid it lands on a whole cell. */
  private def absolutePx(relativePx: Int): Int =
    if usesMeasuredLayout then contentTopPx + relativePx
    else gridMetrics.toPixelY(contentRect.y + relativePx / cellRowPx)

  /** The measured height of a single visual row (the tallest run on it), or the grid row height in cell layout. */
  def rowHeightPx(visualRow: Int): Int =
    if usesMeasuredLayout then heightOf(visualRow) else gridMetrics.lineHeight

  def contentBottomPx: Int =
    gridMetrics.toPixelY(contentRect.bottom)

  def surfaceBottomPx(viewportHeightCells: Int): Int =
    gridMetrics.toPixelY(viewportHeightCells)

  /** The top of the row's text box, below any room its band gives it above. */
  def lineTopPx(visualRow: Int): Int =
    if stacked then absolutePx(relativeLineTop(visualRow))
    else gridMetrics.toPixelY(contentRect.y + visualRow)

  /** The top of the row's band: where the room above its text box begins. */
  def bandTopPx(visualRow: Int): Int =
    if stacked && visualRow < rowCount then absolutePx(relativeBandTops(visualRow)) else lineTopPx(visualRow)

  /** The bottom of the row's band: where the room below its text box ends, and the next row's band begins. */
  def bandBottomPx(visualRow: Int): Int =
    if stacked && visualRow < rowCount then absolutePx(relativeBandTops(visualRow + 1))
    else lineTopPx(visualRow) + rowHeightPx(visualRow)

  /** On a cell grid, the screen row the row's text is drawn on, below the blank rows its heading's space puts above. */
  def screenRow(visualRow: Int): Int =
    if usesMeasuredLayout || !hasSpace then contentRect.y + visualRow
    else contentRect.y + relativeLineTop(visualRow) / cellRowPx

  /** On a cell grid, the blank rows above the row's text: its own room above and every earlier row's room. */
  def blankRowsAbove(visualRow: Int): Int =
    screenRow(visualRow) - contentRect.y - visualRow

  def lineFits(visualRow: Int): Boolean =
    if stacked then lineTopPx(visualRow) < contentBottomPx
    else visualRow < contentRect.height

  def lineVisible(visualRow: Int, viewportHeightCells: Int): Boolean =
    if usesMeasuredLayout then
      val topPx = lineTopPx(visualRow)
      topPx >= contentTopPx &&
      topPx < contentBottomPx &&
      topPx < surfaceBottomPx(viewportHeightCells)
    else
      val row = screenRow(visualRow)
      row >= 0 && row < contentRect.bottom && row < viewportHeightCells

  /** The visual row that owns an absolute surface pixel Y -- the inverse of [[lineTopPx]]. Used by mouse hit-testing so
    * a click on a tall heading row targets that row rather than a uniform-grid guess, and a click in a heading's room
    * targets the heading. Clamps above the first row and below the last.
    */
  def visualRowAt(pixelY: Int): Int =
    if !usesMeasuredLayout && !hasSpace then math.max(0, gridMetrics.toRow(pixelY) - contentRect.y)
    else if usesMeasuredLayout && rowHeightsPx.isEmpty && !hasSpace then
      math.max(0, (pixelY - contentTopPx) / math.max(1, rowLineHeightPx))
    else bandAt(pixelY - contentTopPx)

  /** The visual row that owns a screen row of a cell grid, blank rows included. */
  def visualRowAtScreenRow(screenRowIndex: Int): Int =
    if !hasSpace then math.max(0, screenRowIndex - contentRect.y)
    else bandAt((screenRowIndex - contentRect.y) * cellRowPx)

  private def bandAt(relativePx: Int): Int =
    val firstBelow = relativeBandTops.indexWhere(_ > relativePx)
    val row        = if firstBelow < 0 then rowCount - 1 else firstBelow - 1
    row.max(0)

  def cursorTopPx(visualRow: Int): Int =
    if usesMeasuredLayout then lineTopPx(visualRow)
    else math.max(contentTopPx, lineTopPx(visualRow) - cursorOpticalLiftPx)

  /** A small nudge that lifts a cell-grid cursor's top edge slightly above its row's own top, for a real sub-pixel font
    * (a monospaced code font, say 16px tall) where a couple of spare pixels make the caret look better centred. The
    * `2`-pixel floor below assumes a row several pixels tall to spare; on a grid whose row *is* the pixel unit (TUI's
    * `CellMetricsOne`, `rowLineHeightPx == 1`), that same floor would lift the cursor a full row or more off its real
    * position, so the lift is capped to never exceed half the row -- vanishing entirely once a row has no pixels to
    * spare.
    */
  private def cursorOpticalLiftPx: Int =
    math.min(rowLineHeightPx / 2, math.max(2, math.round(rowLineHeightPx.toFloat * 0.125f)))

object TextRowMetrics:

  // Indexed rather than `lift`ed: the band tops read these for every row each time they are worked out, and `lift`
  // allocates an Option per read.
  private def entryOr(table: Vector[Int], visualRow: Int, fallback: Int): Int =
    if visualRow >= 0 && visualRow < table.length then table(visualRow) else fallback

  /** A snapshot's [[RowStack]] as the metrics built from it carry it. The stack is worked out from the metrics' own
    * fields, so it adds nothing a comparison should see: every carried stack equals every other, and metrics compare
    * and hash by their rows alone.
    */
  final class CarriedRowStack(val stack: Option[RowStack]):

    override def equals(other: Any): Boolean =
      other match
        case _: CarriedRowStack => true
        case _                  => false

    override def hashCode: Int    = 0
    override def toString: String = "CarriedRowStack"

  object CarriedRowStack:
    val none: CarriedRowStack = CarriedRowStack(None)

  /** Where each row's band starts, worked out from every table and setting it depends on, which it keeps so a reader
    * can tell whether it still describes the rows it is handed.
    */
  final class RowStack private (
      rowHeightsPx: Vector[Int],
      rowSpaceBeforePx: Vector[Int],
      rowSpaceAfterPx: Vector[Int],
      rowLineHeightPx: Int,
      usesMeasuredLayout: Boolean,
      val hasSpace: Boolean,
      val relativeBandTops: Vector[Int]
  ):

    /** Whether this stack was worked out from exactly these tables -- the same instances, so no row is compared. */
    def stacks(
      heightsPx: Vector[Int],
      spaceBeforePx: Vector[Int],
      spaceAfterPx: Vector[Int],
      lineHeightPx: Int,
      measured: Boolean
    ): Boolean =
      (heightsPx eq rowHeightsPx) && (spaceBeforePx eq rowSpaceBeforePx) && (spaceAfterPx eq rowSpaceAfterPx) &&
        lineHeightPx == rowLineHeightPx && measured == usesMeasuredLayout

  object RowStack:

    def of(
      rowHeightsPx: Vector[Int],
      rowSpaceBeforePx: Vector[Int],
      rowSpaceAfterPx: Vector[Int],
      rowLineHeightPx: Int,
      usesMeasuredLayout: Boolean
    ): RowStack =
      val hasSpace  = rowSpaceBeforePx.exists(_ > 0) || rowSpaceAfterPx.exists(_ > 0)
      val cellRowPx = math.max(1, rowLineHeightPx)
      val rowCount  = math.max(rowHeightsPx.length, math.max(rowSpaceBeforePx.length, rowSpaceAfterPx.length))
      def textBoxPx(row: Int): Int =
        if usesMeasuredLayout then math.max(1, entryOr(rowHeightsPx, row, rowLineHeightPx)) else cellRowPx
      val tops =
        if usesMeasuredLayout || hasSpace then
          Vector
            .range(0, rowCount)
            .scanLeft(0)((top, row) =>
              top + entryOr(rowSpaceBeforePx, row, 0) + textBoxPx(row) + entryOr(rowSpaceAfterPx, row, 0)
            )
        else Vector.empty
      new RowStack(
        rowHeightsPx,
        rowSpaceBeforePx,
        rowSpaceAfterPx,
        rowLineHeightPx,
        usesMeasuredLayout,
        hasSpace,
        tops
      )

  /** The metrics of a pane painting `snapshot` into `contentRect`: each visual line's own height, and the room around
    * it only when some line has any, so a pane without heading space stacks exactly as it always has.
    */
  def forSnapshot(
    contentRect: LayoutRect,
    gridMetrics: CellMetrics,
    snapshot: TextLayoutSnapshot,
    measured: Boolean
  ): TextRowMetrics =
    val stack = snapshot.rowStack(measured)
    TextRowMetrics(
      contentRect = contentRect,
      gridMetrics = gridMetrics,
      rowLineHeightPx = snapshot.lineHeightPx,
      usesMeasuredLayout = measured,
      rowHeightsPx = snapshot.rowHeightsPx,
      rowSpaceBeforePx = snapshot.rowSpaceBeforePx,
      rowSpaceAfterPx = snapshot.rowSpaceAfterPx,
      rowStack = CarriedRowStack(Some(stack))
    )
