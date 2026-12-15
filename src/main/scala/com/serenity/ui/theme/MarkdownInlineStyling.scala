package com.serenity.ui.theme

import scala.annotation.tailrec

import com.serenity.markdown.MarkdownInlineSpans.{Run, Style}
import com.serenity.ui.color.RenderColor

/** How the stretches [[com.serenity.markdown.MarkdownInlineSpans]] finds are measured and painted. Layout and the draw
  * path both go through [[textStyle]], so the glyphs painted are the ones whose advances were measured.
  */
object MarkdownInlineStyling:

  /** The JDK's generic monospaced family, which a code span is set in over proportional text. */
  private val MonospacedFamily = "Monospaced"

  /** Code is set in a monospaced face unless the buffer's font already is one. A heading's text takes its weight,
    * slant, family and size from `headings`, the size being its multiple of the buffer's font, `baseFontSize` points.
    */
  def textStyle(style: Style, baseIsMonospaced: Boolean, baseFontSize: Float, headings: HeadingSettings): TextStyle =
    val heading = Option.when(style.headingLevel > 0)(headings.textStyle(style.headingLevel))
    TextStyle(
      isBold = style.bold || heading.exists(_.isBold),
      isItalic = style.italic || heading.exists(_.isItalic),
      isUnderlined = heading.exists(_.isUnderlined),
      isStrikethrough = style.strike,
      fontFamily = Option
        .when(style.code && !baseIsMonospaced)(MonospacedFamily)
        .orElse(heading.flatMap(_.fontFamily)),
      fontSize = Option.when(style.headingLevel > 0)(baseFontSize * headings.sizeMultiple(style.headingLevel))
    )

  /** `segments`, the highlighted pieces of a visual line whose first character is at buffer column `startColumn`, split
    * wherever `runs` change and restyled: content takes its emphasis, code, size or muted style, and a marker is drawn
    * muted, or in the background colour when `hideMarkers` -- it then has no width, so nothing of it shows. A cell grid
    * gives every painted character a cell, so there a hidden marker is left out instead (`onCells`). Pieces outside
    * every run are untouched.
    */
  def restyle(
    segments: List[StyledText],
    runs: Vector[Run],
    startColumn: Int,
    hideMarkers: Boolean,
    theme: Theme,
    baseIsMonospaced: Boolean,
    baseFontSize: Float,
    headings: HeadingSettings,
    onCells: Boolean = false,
    cellPadding: Map[Int, Int] = Map.empty
  ): List[StyledText] =
    val (_, result) = segments.foldLeft((startColumn, List.empty[StyledText])) {
      case ((column, acc), segment) =>
        val (_, pieces) = split(segment, column, runs).foldLeft((column, List.empty[StyledText])) {
          case ((at, kept), (piece, run)) =>
            val drawn =
              if onCells && hideMarkers && run.exists(_.isMarker) then Nil
              else
                val styled =
                  run.fold(piece)(restyledPiece(piece, _, hideMarkers, theme, baseIsMonospaced, baseFontSize, headings))
                if onCells then onCellGrid(styled, at, run, cellPadding) else List(styled)
            (at + piece.content.length, kept ++ drawn)
        }
        (column + segment.content.length, acc ++ pieces)
    }
    result

  /** A table's pipes as box-drawing lines, and each padded column followed by its padding's blank cells. A pipe is a
    * muted piece of a table row that is not a marker.
    */
  private def onCellGrid(
    piece: StyledText,
    firstColumn: Int,
    run: Option[Run],
    cellPadding: Map[Int, Int]
  ): List[StyledText] =
    val boxed =
      if run.exists(covering => covering.style.muted && !covering.isMarker) then
        piece.copy(content = piece.content.replace('|', '│'))
      else piece
    val padded = (firstColumn until firstColumn + boxed.content.length).filter(cellPadding.contains)
    if padded.isEmpty then List(boxed)
    else
      val cuts = (padded.map(_ - firstColumn + 1) :+ boxed.content.length).distinct
      val (_, parts) = cuts.foldLeft((0, List.empty[StyledText])) {
        case ((from, acc), until) =>
          val text    = boxed.copy(content = boxed.content.substring(from, until))
          val padding = cellPadding.getOrElse(firstColumn + until - 1, 0)
          val blank   = Option.when(padding > 0)(boxed.copy(content = " " * padding, style = TextStyle.normal))
          (until, acc ++ (text :: blank.toList))
      }
      parts.filter(_.content.nonEmpty)

  private def restyledPiece(
    piece: StyledText,
    run: Run,
    hideMarkers: Boolean,
    theme: Theme,
    baseIsMonospaced: Boolean,
    baseFontSize: Float,
    headings: HeadingSettings
  ): StyledText =
    if run.isMarker then
      if hideMarkers then
        piece.copy(style = TextStyle.normal, foregroundColor = theme.background, backgroundColor = theme.background)
      else piece.copy(style = TextStyle.normal, foregroundColor = theme.muted)
    else
      // The highlighter sets a heading's text bold; whether it is bold is the heading settings' to say, as measured.
      val highlighted = if run.style.headingLevel > 0 then piece.style.copy(isBold = false) else piece.style
      piece.copy(
        style = highlighted.combine(textStyle(run.style, baseIsMonospaced, baseFontSize, headings)),
        foregroundColor = foreground(piece, run, theme, headings),
        backgroundColor = if run.style.code then theme.panel.background else piece.backgroundColor
      )

  private def foreground(piece: StyledText, run: Run, theme: Theme, headings: HeadingSettings): RenderColor =
    if run.style.muted then theme.muted
    else if run.style.headingLevel > 0 then
      headingForeground(piece.foregroundColor, run.style.headingLevel, theme, headings)
    else piece.foregroundColor

  /** The colour a level-`level` Markdown heading's text is painted in, given the colour `painted` the highlighter gave
    * it. Only the theme's heading colour is replaced, not a link's or a code span's inside the heading.
    */
  def headingForeground(painted: RenderColor, level: Int, theme: Theme, headings: HeadingSettings): RenderColor =
    if painted == theme.colorFor(SyntaxElement.Heading).foreground then
      headings.colourFor(level, markdown = true).resolve(theme)
    else painted

  /** `segment` cut at the edges of the runs it overlaps, each piece with the run covering it, if any. */
  private def split(segment: StyledText, firstColumn: Int, runs: Vector[Run]): List[(StyledText, Option[Run])] =
    val lastColumn = firstColumn + segment.content.length

    @tailrec
    def from(column: Int, acc: List[(StyledText, Option[Run])]): List[(StyledText, Option[Run])] =
      if column >= lastColumn then acc.reverse
      else
        val covering = runs.find(run => run.startColumn <= column && column < run.endColumn)
        val end = covering match
          case Some(run) => math.min(run.endColumn, lastColumn)
          case None =>
            math.min(runs.find(_.startColumn > column).map(_.startColumn).getOrElse(lastColumn), lastColumn)
        val piece = segment.copy(content = segment.content.substring(column - firstColumn, end - firstColumn))
        from(end, (piece, covering) :: acc)

    from(firstColumn, Nil)
