package com.serenity.markdown

/** How the cells of a pipe table are padded so its pipes line up. A cell's width is the distance from the pipe before
  * it to the pipe after it; every row pads each cell up to the widest of its column, by giving one column an extra
  * advance (see the layout's `LineFontResolver.extraAdvances`). Measuring is the layout's job; this is the geometry.
  */
object MarkdownTableColumns:

  enum Alignment:
    case Left, Right, Center

  /** The width of each column of a table fitted to a pane, and whether even the narrowest widths overflow it, so the
    * table is cut at the pane's edge.
    */
  final case class FittedWidths(widths: Vector[Int], cut: Boolean)

  /** A column is narrowed below this many cells only when the table would otherwise be cut: narrower, a column of prose
    * holds a word or two a row.
    */
  val MinimumColumnCells = 6

  /** The narrowest a column ever gets: its padding cell and one character, so every row of it still shows text. */
  val NarrowestColumnCells = 2

  /** The columns of `natural` widths fitted to `available` cells. They keep their natural widths when those fit.
    * Otherwise each first gets its minimum (its natural width or [[MinimumColumnCells]], the smaller), and the room
    * left is shared max-min fairly from the column that wants least, so narrow columns keep their width and only wide
    * ones shrink. When the minimums don't fit, each column starts from its narrowest (its natural width or
    * [[NarrowestColumnCells]]); a column whose whole text is within its minimum keeps that natural width first, from
    * the narrowest such column, while the rest can still take their narrowest; and the room left is shared the same way
    * up to the minimums. Only when even the narrowest don't fit is the table cut.
    */
  def fitWidths(natural: Vector[Int], available: Int): FittedWidths =
    val minimums  = natural.map(width => math.min(width, MinimumColumnCells))
    val narrowest = natural.map(width => math.min(width, NarrowestColumnCells))
    if natural.sum <= available then FittedWidths(natural, cut = false)
    else if minimums.sum <= available then FittedWidths(shared(minimums, natural, available), cut = false)
    else if narrowest.sum <= available then
      FittedWidths(shared(wholeWhereTheyFit(natural, narrowest, available), minimums, available), cut = false)
    else FittedWidths(narrowest, cut = true)

  /** `narrowest`, with each column whose natural width is within the minimum widened to it, from the narrowest such
    * column, while the widths still fit `available`.
    */
  private def wholeWhereTheyFit(natural: Vector[Int], narrowest: Vector[Int], available: Int): Vector[Int] =
    natural.indices
      .filter(index => natural(index) <= MinimumColumnCells)
      .sortBy(natural)
      .foldLeft(narrowest) { (widths, index) =>
        val widened = widths.updated(index, natural(index))
        if widened.sum <= available then widened else widths
      }

  /** `floors` grown towards `caps` with the room `available` leaves, max-min fairly from the column that wants least.
    */
  private def shared(floors: Vector[Int], caps: Vector[Int], available: Int): Vector[Int] =
    val wants = floors.indices.sortBy(index => caps(index) - floors(index))
    val (_, extras) = wants.zipWithIndex.foldLeft((available - floors.sum, Map.empty[Int, Int])) {
      case ((room, grown), (index, rank)) =>
        val share = math.min(caps(index) - floors(index), room / (wants.length - rank))
        (room - share, grown.updated(index, share))
    }
    floors.indices.map(index => floors(index) + extras.getOrElse(index, 0)).toVector

  /** The widest cell of each column, in pixels, measured with the markers hidden, and the column alignments. */
  final case class Columns(widthsPx: Vector[Float], alignments: Vector[Alignment])

  /** The text of a row between two pipes, `[start, end)`; `end` is the column of the closing pipe, or the line's length
    * for a last cell that has none.
    */
  final case class Cell(start: Int, end: Int):
    def hasClosingPipe(line: String): Boolean = end < line.length

  private val PaddingThresholdPx = 0.01f

  def cells(line: String): Vector[Cell] =
    val pipes   = MarkdownBlockSpans.pipeColumns(line)
    val leading = pipes.headOption.exists(first => line.take(first).forall(_.isWhitespace))
    val starts  = if leading then pipes.map(_ + 1) else 0 +: pipes.map(_ + 1)
    val ends    = pipes.drop(if leading then 1 else 0) :+ line.length
    val all     = starts.zip(ends).map { case (start, end) => Cell(start, end) }
    all.lastOption.filter(last => pipes.nonEmpty && line.substring(last.start, last.end).forall(_.isWhitespace)) match
      case Some(_) => all.dropRight(1)
      case None    => all

  def alignments(delimiterRow: String): Vector[Alignment] =
    cells(delimiterRow).map { cell =>
      val text = delimiterRow.substring(cell.start, cell.end).trim
      if text.startsWith(":") && text.endsWith(":") && text.length > 1 then Alignment.Center
      else if text.endsWith(":") then Alignment.Right
      else Alignment.Left
    }

  /** The extra advance, by column of `line`, that pads each pipe-terminated cell from its measured `cellWidthsPx` up to
    * its column's width. The padding sits where the alignment puts it: after the text, before it, or split. It never
    * lands on a hidden column, which has no advance to widen.
    */
  def extraAdvances(
    line: String,
    cellWidthsPx: Vector[Float],
    columns: Columns,
    isHidden: Int => Boolean
  ): Map[Int, Float] =
    cells(line).zipWithIndex.foldLeft(Map.empty[Int, Float]) {
      case (found, (cell, index)) =>
        val padding = columns.widthsPx.lift(index).getOrElse(0.0f) - cellWidthsPx.lift(index).getOrElse(0.0f)
        if !cell.hasClosingPipe(line) || padding < PaddingThresholdPx then found
        else
          val lastVisible = (cell.end - 1 to cell.start by -1).find(!isHidden(_))
          val openingPipe = Option.when(cell.start > 0)(cell.start - 1)
          val targets: List[(Int, Float)] = columns.alignments.lift(index).getOrElse(Alignment.Left) match
            case Alignment.Left  => lastVisible.orElse(openingPipe).map((_, padding)).toList
            case Alignment.Right => openingPipe.orElse(lastVisible).map((_, padding)).toList
            case Alignment.Center =>
              (openingPipe, lastVisible) match
                case (Some(opening), Some(last)) => List((opening, padding / 2), (last, padding - padding / 2))
                case (opening, last)             => opening.orElse(last).map((_, padding)).toList
          targets.foldLeft(found) {
            case (acc, (column, share)) => acc.updated(column, acc.getOrElse(column, 0.0f) + share)
          }
    }
