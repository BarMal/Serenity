package com.serenity.ui.layout

import com.serenity.config.ListRowShape

/** The named parts of a palette or settings row. `trailing` holds what sits at the row's right edge: a category, a
  * value or a state, then a key binding.
  */
final case class ListRowParts(
    title: OverlaySegment,
    description: Option[OverlaySegment] = None,
    trailing: Option[OverlaySegment] = None,
    // The indices in the title's text a search matched, underlined in the accent colour. Here rather than on the
    // segment, which every surface builds by the hundred each frame and should not grow for one row kind's use.
    titleMatches: Vector[Int] = Vector.empty
):
  def segments: List[OverlaySegment] = title :: description.toList ++ trailing.toList

/** A part's fitted text and where it starts: `x` in the measure's units from the row's left edge, `line` 0 or 1. */
final case class ListRowPiece(text: String, x: Double, line: Int)

final case class ListRowPlacement(
    title: Option[ListRowPiece],
    description: Option[ListRowPiece],
    trailing: Option[ListRowPiece]
)

/** Places a list row's parts in a row `width` wide. Units are whatever `measure` returns: cells on a cell grid, pixels
  * on a surface that measures text (with `gap` one cell's width). When room runs out the description gives way first,
  * then the trailing part, and the title last. `titleMeasure` measures the title in the face it is drawn in, which is
  * bold on a selected row.
  */
object ListRowLayout:

  val Ellipsis = "…"

  def place(
    parts: ListRowParts,
    shape: ListRowShape,
    width: Double,
    gap: Double,
    measure: String => Double,
    titleMeasure: Option[String => Double] = None
  ): ListRowPlacement =
    val measureTitle = titleMeasure.getOrElse(measure)
    val title        = piece(parts.title.text, width, measureTitle, x = _ => 0.0, line = 0)
    val titleRight   = title.fold(0.0)(placed => measureTitle(placed.text))
    val trailing =
      parts.trailing.flatMap(segment =>
        piece(segment.text, width - titleRight - gap, measure, x = text => width - measure(text), line = 0)
      )
    val description = shape match
      case ListRowShape.TwoLine =>
        parts.description.flatMap(segment => piece(segment.text, width, measure, x = _ => 0.0, line = 1))
      case ListRowShape.OneLine =>
        val trailingRoom = trailing.fold(0.0)(placed => measure(placed.text) + gap)
        parts.description.flatMap(segment =>
          piece(segment.text, width - titleRight - gap - trailingRoom, measure, x = _ => titleRight + gap, line = 0)
        )
    ListRowPlacement(title, description, trailing)

  /** The gap between a two-line row's title and description, when its box has room to centre them as one block. */
  val LineGapPx = 2.0

  /** How far `line` (0 or 1) of a row moves down from where a cell grid puts it (line 0 at the top, line 1 a cell
    * below): a two-line row in a box with room for both lines and [[LineGapPx]] centres them as one block, so the
    * padding above and below is a share of the row and grows with the text. A box without that room keeps the lines a
    * cell apart. Asked per line rather than as a pair, so painting a row allocates nothing for it.
    */
  def lineOffsetPx(shape: ListRowShape, heightPx: Double, lineHeightPx: Double, line: Int): Double =
    val blockPx = 2 * lineHeightPx + LineGapPx
    if shape == ListRowShape.TwoLine && heightPx >= blockPx then
      (heightPx - blockPx) / 2 + (if line == 0 then 0.0 else LineGapPx)
    else 0.0

  /** The longest prefix of `text` that fits `room` once it ends in [[Ellipsis]], or `text` itself when it fits. */
  def fit(text: String, room: Double, measure: String => Double): String =
    if measure(text) <= room then text
    else
      Iterator
        .range(text.length - 1, -1, -1)
        .map(length => text.take(length) + Ellipsis)
        .find(measure(_) <= room)
        .getOrElse("")

  private def piece(
    text: String,
    room: Double,
    measure: String => Double,
    x: String => Double,
    line: Int
  ): Option[ListRowPiece] =
    Option(fit(text, room, measure)).filter(_.nonEmpty).map(fitted => ListRowPiece(fitted, x(fitted), line))
