package com.serenity.ui.layout

import com.serenity.config.ListRowShape

/** The named parts of a palette or settings row. `trailing` holds what sits at the row's right edge: a category, a
  * value or a state, then a key binding.
  */
final case class ListRowParts(
    title: OverlaySegment,
    description: Option[OverlaySegment] = None,
    trailing: Option[OverlaySegment] = None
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
