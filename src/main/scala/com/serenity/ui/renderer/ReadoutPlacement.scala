package com.serenity.ui.renderer

import scala.annotation.tailrec

/** Where the cursor readout (#3225) is painted: one quiet line two cells after the end of the caret's line or, when
  * that leaves too little room, right-aligned on the pane's bottom row. It never wraps -- too long a readout ends in an
  * ellipsis -- and it is never painted over the document's text: with no room anywhere it is not painted at all.
  */
object ReadoutPlacement:

  /** A visual row of the pane: the buffer line it shows and where its text ends, in pixels from the content's left. */
  final case class Row(bufferLine: Int, endPx: Float)

  final case class Placed(row: Int, xPx: Float, text: String)

  private val GapCells     = 2
  private val MinRoomCells = 12
  private val Ellipsis     = "…"

  def of(
    rows: Vector[Row],
    caretLine: Int,
    contentWidthPx: Float,
    cellWidthPx: Float,
    text: String,
    measure: String => Float
  ): Option[Placed] =
    val gapPx = GapCells * cellWidthPx
    val endOfLine = rows.lastIndexWhere(_.bufferLine == caretLine) match
      case -1 => None
      case row =>
        val xPx = rows(row).endPx + gapPx
        Option
          .when(contentWidthPx - xPx >= MinRoomCells * cellWidthPx)(
            fitted(text, contentWidthPx - xPx, measure).map(Placed(row, xPx, _))
          )
          .flatten
    endOfLine.orElse(
      Option.when(rows.exists(_.bufferLine == caretLine) && rows.nonEmpty)(rows.size - 1).flatMap { bottom =>
        val roomPx = contentWidthPx - rows(bottom).endPx - gapPx
        fitted(text, roomPx, measure).map(shown => Placed(bottom, contentWidthPx - measure(shown), shown))
      }
    )

  /** `text` as it fits in `roomPx`: whole, or cut and ended in an ellipsis; none when not even that fits. */
  private def fitted(text: String, roomPx: Float, measure: String => Float): Option[String] =
    @tailrec
    def cut(keep: Int): Option[String] =
      if keep <= 0 then None
      else
        val candidate = text.take(keep) + Ellipsis
        if measure(candidate) <= roomPx then Some(candidate) else cut(keep - 1)
    if roomPx <= 0 then None
    else if measure(text) <= roomPx then Some(text)
    else cut(text.length - 1)
