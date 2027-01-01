package com.serenity.ui.renderer

import com.serenity.text.TextEditing
import com.serenity.ui.layout.{CellMetrics, OverlayRow, OverlayRowLayout}

/** A row as it is drawn: all of it where it fits, and otherwise scrolled to keep its caret in view. */
final private[renderer] case class OverlayRowView(row: OverlayRow, useMeasuredCursor: Boolean)

private[renderer] object OverlayRowView:

  /** What a surface that measures text measures a row with. */
  final case class Measure(font: FontSpec, cells: CellMetrics, advances: MeasuredTextAdvances)

  def of(row: OverlayRow, width: Int, measure: Option[Measure]): OverlayRowView =
    val useMeasuredCursor = row.cursorColumn.nonEmpty
    val scrollOffset =
      row.layout match
        case OverlayRowLayout.Plain | OverlayRowLayout.Split =>
          row.cursorColumn.fold(0)(column =>
            measure.fold(scrolledCells(row.plainText, column, width))(scrolledPx(row, column, width, _))
          )
        case OverlayRowLayout.Columns | OverlayRowLayout.PriorityColumns | OverlayRowLayout.Distributed |
            OverlayRowLayout.List(_, _) =>
          0

    if scrollOffset == 0 then OverlayRowView(row, useMeasuredCursor)
    else
      val rest = row.plainText.drop(scrollOffset)
      OverlayRowView(
        row.copy(
          plainText = if measure.isEmpty then rest.take(width) else rest,
          cursorColumn = row.cursorColumn.map(_ - scrollOffset).filter(_ >= 0),
          preedit = row.preedit.map(_.shifted(-scrollOffset)),
          ghost = None,
          segments = Nil,
          layout = OverlayRowLayout.Plain
        ),
        useMeasuredCursor
      )

  private def scrolledCells(text: String, column: Int, width: Int): Int =
    if text.length > width then math.max(0, math.min(column - width + 1, text.length - width)) else 0

  /** The fewest letters to leave out at the left for what is before the caret to fit. No letter made of several
    * characters is cut in two.
    */
  private def scrolledPx(row: OverlayRow, column: Int, width: Int, measure: Measure): Int =
    val face                     = OverlayRowFace.of(row, measure.font)
    val roomPx                   = width * measure.cells.charWidth
    val before                   = row.plainText.take(column)
    def fits(from: Int): Boolean = measure.advances.advanceOf(before.drop(from), face) <= roomPx
    if fits(0) then 0
    else
      @scala.annotation.tailrec
      def fewest(tooFew: Int, enough: Int): Int =
        if enough - tooFew <= 1 then enough
        else
          val middle = (tooFew + enough) / 2
          if fits(middle) then fewest(tooFew, middle) else fewest(middle, enough)
      val offset = fewest(0, before.length)
      val letter = TextEditing.graphemeBoundaryBeforeOrAt(row.plainText, offset)
      if letter == offset then offset else TextEditing.nextGraphemeBoundary(row.plainText, letter)
