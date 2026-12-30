package com.serenity.ui.renderer

import com.serenity.config.ListRowShape
import com.serenity.ui.layout.{CellMetrics, ListRowLayout, ListRowParts, OverlayRow, OverlayRowLayout, OverlaySegment}

/** Where a row's caret goes, for each [[OverlayRowLayout]]: the cell its measured run starts on and the text before the
  * caret in that run. Split out of [[OverlayRowPainter]], which draws the caret there.
  */
private[renderer] object OverlayRowCaret:

  /** `offsetPx` places a measured run that does not start on a cell: a list row's right-aligned value. */
  final case class CursorPlacement(
      x: Int,
      textBeforeCursor: String,
      useMeasured: Boolean = false,
      offsetPx: Double = 0.0
  ):
    def cellColumn: Int =
      textBeforeCursor.length

  def placement(
    row: OverlayRow,
    x: Int,
    width: Int,
    cursorColumn: Int,
    useMeasuredCursor: Boolean
  ): Option[CursorPlacement] =
    row.layout match
      case OverlayRowLayout.Plain =>
        Some(plainCursorPlacement(row, x + row.leadingPadding.max(0).min(width), cursorColumn, useMeasuredCursor))
      case OverlayRowLayout.Split =>
        splitCursorPlacement(row, x, width, cursorColumn)
      case OverlayRowLayout.Columns | OverlayRowLayout.PriorityColumns =>
        columnCursorPlacement(row, x, width, cursorColumn)
      case OverlayRowLayout.Distributed | OverlayRowLayout.List(_, _) =>
        None

  /** Each segment starts on the cell its text has in the row's, wherever the measured text before it ends, so the caret
    * is measured from the start of the segment it is in.
    */
  private def plainCursorPlacement(
    row: OverlayRow,
    x: Int,
    cursorColumn: Int,
    useMeasuredCursor: Boolean
  ): CursorPlacement =
    val column = cursorColumn.max(0).min(row.plainText.length)
    val starts = row.segments.scanLeft(0)((start, segment) => start + segment.text.length + 1).dropRight(1)
    val start  = starts.takeWhile(_ <= column).lastOption.getOrElse(0)
    CursorPlacement(x + start, row.plainText.slice(start, column), useMeasuredCursor)

  private def splitCursorPlacement(
    row: OverlayRow,
    x: Int,
    width: Int,
    cursorColumn: Int
  ): Option[CursorPlacement] =
    row.segments match
      case left :: rightSegments if rightSegments.nonEmpty =>
        val rightTexts     = rightSegments.map(_.text)
        val rightGroupText = rightTexts.mkString(" ")
        val rightStartCol  = left.text.length + 1
        val rightStartX =
          if row.cursorColumn.nonEmpty then x + rightStartCol
          else
            val rightGroupWidth = math.min(width, rightGroupText.length)
            x + math.max(0, width - rightGroupWidth)
        if cursorColumn <= left.text.length then
          Some(CursorPlacement(x, left.text.take(cursorColumn.max(0).min(left.text.length)), useMeasured = true))
        else
          val localColumn = (cursorColumn - rightStartCol).max(0).min(rightGroupText.length)
          Some(CursorPlacement(rightStartX, rightGroupText.take(localColumn), useMeasured = true))
      case _ =>
        Some(CursorPlacement(x, row.plainText.take(cursorColumn.max(0).min(row.plainText.length))))

  /** A setting's value is the third column: against the right edge when it is the last, and at the left of its column
    * when the default follows it. Both follow it in the row's text, so the caret is counted back from the value's end.
    */
  private def columnCursorPlacement(
    row: OverlayRow,
    x: Int,
    width: Int,
    cursorColumn: Int
  ): Option[CursorPlacement] =
    def inValue(
      value: OverlaySegment,
      after: List[OverlaySegment],
      columnX: Int,
      columnWidth: Int,
      alignRight: Boolean
    ) =
      val shown    = OverlayColumnRowRenderer.fitCellText(value.text, columnWidth)
      val valueEnd = row.plainText.length - after.map(_.text.length + 1).sum
      val before   = shown.take((value.text.length - (valueEnd - cursorColumn).max(0)).max(0))
      val valueX   = if alignRight then columnX + math.max(0, columnWidth - shown.length) else columnX
      Some(CursorPlacement(valueX, before, useMeasured = true))
    row.segments match
      case _ :: _ :: value :: Nil if value.selected =>
        val (labelWidth, hintWidth, valueWidth) = OverlayColumnRowRenderer.threeColumnWidths(width)
        inValue(value, Nil, x + labelWidth + hintWidth + 2, valueWidth, alignRight = true)
      case _ :: _ :: value :: default :: Nil if value.selected =>
        val (labelWidth, hintWidth, valueWidth, _) = OverlayColumnRowRenderer.fourColumnWidths(width)
        inValue(value, List(default), x + labelWidth + hintWidth + 2, valueWidth, alignRight = false)
      case _ =>
        Some(CursorPlacement(x, row.plainText.take(cursorColumn.max(0).min(row.plainText.length))))

  /** [[placement]] for every layout, a list row's included: its caret is in the value it is editing, wherever the row's
    * layout put that value, so it needs the measure the row was laid out with.
    */
  def placementFor(
    row: OverlayRow,
    x: Int,
    width: Int,
    cursorColumn: Int,
    useMeasuredCursor: Boolean,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    measuresText: Boolean,
    textInsetPx: Double
  ): Option[CursorPlacement] =
    row.layout match
      case OverlayRowLayout.List(shape, parts) =>
        listPlacement(row, shape, parts, x, width, cursorColumn, font, cellMetrics, advances, measuresText, textInsetPx)
      case _ => placement(row, x, width, cursorColumn, useMeasuredCursor)

  private def listPlacement(
    row: OverlayRow,
    shape: ListRowShape,
    parts: ListRowParts,
    x: Int,
    width: Int,
    cursorColumn: Int,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    measuresText: Boolean,
    textInsetPx: Double
  ): Option[CursorPlacement] =
    // A row only carries a caret while its value is being edited, and the value is always the trailing part.
    parts.trailing.flatMap { value =>
      val valueStart  = row.plainText.length - value.text.length
      val before      = value.text.take((cursorColumn - valueStart).max(0).min(value.text.length))
      val cellWidthPx = cellMetrics.charWidth.toDouble
      if measuresText && cellWidthPx > 0 then
        val titleFont                            = if row.selected then font.copy(bold = true) else font
        def measured(text: String, in: FontSpec) = if text.isEmpty then 0.0 else advances.advanceOf(text, in).toDouble
        val roomPx                               = math.max(0.0, width * cellWidthPx - 2 * textInsetPx)
        ListRowLayout
          .place(parts, shape, roomPx, cellWidthPx, measured(_, font), Some(measured(_, titleFont)))
          .trailing
          .map(piece => CursorPlacement(x, before, useMeasured = true, offsetPx = piece.x))
      else
        ListRowLayout
          .place(parts, shape, width.toDouble, 1.0, _.length.toDouble)
          .trailing
          .map(piece => CursorPlacement(x + piece.x.toInt, before))
    }
