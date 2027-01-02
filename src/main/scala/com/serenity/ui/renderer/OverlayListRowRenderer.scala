package com.serenity.ui.renderer

import scala.annotation.tailrec

import com.serenity.config.ListRowShape
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, ListRowLayout, ListRowParts, ListRowPiece, OverlaySegment, OverlayTone}
import com.serenity.ui.theme.{TextStyle, Theme}

/** Paints a palette or settings list row from [[ListRowLayout]]'s placement. A surface that measures text places and
  * cuts the parts by pixels, one cell's width apart; a cell grid does both in cells. A selected row's title alone is
  * drawn in the focus style: the row's tint already marks the selection.
  */
private[renderer] object OverlayListRowRenderer:

  def render(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    shape: ListRowShape,
    parts: ListRowParts,
    selected: Boolean,
    theme: Theme,
    rowForeground: RenderColor,
    rowBackground: RenderColor,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    pixelY: Option[Int],
    textInsetPx: Double,
    pixelHeight: Option[Int],
    baselinePx: Int
  ): Unit =
    val cellWidthPx = cellMetrics.charWidth.toDouble
    val measuring   = surface.text.measuresText && cellWidthPx > 0
    val placement =
      if measuring then
        // The glyph pass is shifted in by the inset, so the trailing part keeps the same margin on the right.
        val roomPx    = math.max(0.0, width * cellWidthPx - 2 * textInsetPx)
        val titleFont = if selected && theme.focusStyle.isBold then font.copy(bold = true) else font
        ListRowLayout.place(
          parts,
          shape,
          roomPx,
          cellWidthPx,
          text => measured(text, advances, font),
          Some(text => measured(text, advances, titleFont))
        )
      else ListRowLayout.place(parts, shape, width.toDouble, 1.0, _.length.toDouble)
    val unitPx    = if measuring then 1.0 else cellWidthPx
    val firstLine = pixelY.getOrElse(cellMetrics.toPixelY(y))
    val heightPx  = pixelHeight.getOrElse(2 * cellMetrics.lineHeight)
    def lineOffsetPx(line: Int): Double =
      if measuring then ListRowLayout.lineOffsetPx(shape, heightPx.toDouble, cellMetrics.lineHeight.toDouble, line)
      else 0.0

    def draw(piece: ListRowPiece, segment: OverlaySegment, bold: Boolean): Unit =
      val offsetPx = piece.x * unitPx
      val column   = if measuring then math.floor(offsetPx / cellWidthPx).toInt else piece.x.toInt
      val lineY    = y + piece.line
      // A segment fills a background as many cells wide as it has characters, which on a measuring surface runs past
      // its glyphs; the row's own background is already down, so the fill is kept inside the row.
      def clipped(paint: => Unit): Unit =
        surface.panelOutlines.fold(paint)(_.withRectClip(x, lineY, width, 1)(paint))
      // The glyph pass is shifted in by the text inset, so the clip steps back out to sit on the row itself.
      surface.text.withLogicalPixelRow(lineY, firstLine + piece.line * cellMetrics.lineHeight) {
        surface.pixels.withPixelTranslation(-textInsetPx, lineOffsetPx(piece.line)) {
          clipped {
            val inRow = if measuring then offsetPx - column * cellWidthPx else 0.0
            surface.pixels.withPixelTranslation(textInsetPx + inRow, 0.0) {
              if bold then surface.enableStyle(theme.focusStyle)
              OverlaySegmentRowRenderer.renderSegmentText(
                surface,
                x + column,
                lineY,
                piece.text.length,
                piece.text,
                segment,
                theme,
                rowForeground,
                rowBackground,
                font
              )
              if bold then surface.disableStyle(theme.focusStyle)
            }
          }
        }
      }

    // A pass of its own after the title's, in the same translations, so a rule or a redrawn letter lands where its
    // glyph was drawn. Kept out of `draw`: a bigger `draw` stops the JIT inlining it, and every row then allocates the
    // closures it used to keep off the heap.
    def underlineTitle(piece: ListRowPiece, segment: OverlaySegment, matches: Vector[Int], bold: Boolean): Unit =
      val offsetPx = piece.x * unitPx
      val column   = if measuring then math.floor(offsetPx / cellWidthPx).toInt else piece.x.toInt
      val lineY    = y + piece.line
      val inRow    = if measuring then offsetPx - column * cellWidthPx else 0.0
      surface.text.withLogicalPixelRow(lineY, firstLine + piece.line * cellMetrics.lineHeight) {
        surface.pixels.withPixelTranslation(-textInsetPx, lineOffsetPx(piece.line)) {
          surface.panelOutlines.fold(underlineMatches(piece, segment, matches, column, inRow, lineY, bold))(
            _.withRectClip(x, lineY, width, 1)(underlineMatches(piece, segment, matches, column, inRow, lineY, bold))
          )
        }
      }

    def underlineMatches(
      piece: ListRowPiece,
      segment: OverlaySegment,
      matches: Vector[Int],
      column: Int,
      inRow: Double,
      lineY: Int,
      bold: Boolean
    ): Unit = surface.pixels.withPixelTranslation(textInsetPx + inRow, 0.0) {
      if bold then surface.enableStyle(theme.focusStyle)
      val cut    = piece.text != segment.text && piece.text.endsWith(ListRowLayout.Ellipsis)
      val shown  = if cut then piece.text.length - 1 else piece.text.length
      val colour = matchColour(theme, rowBackground, selected)
      if measuring then
        val measureFont = if bold && theme.focusStyle.isBold then font.copy(bold = true) else font
        val startPx     = cellMetrics.toPixelX(x + column).toDouble
        val ruleY       = firstLine + piece.line * cellMetrics.lineHeight + baselinePx + 1
        val ruleHeight  = math.max(1, math.round(cellMetrics.lineHeight / 14.0).toInt)
        eachMatchedRun(matches, shown) { (from, until) =>
          val left     = startPx + measured(piece.text.substring(0, from), advances, measureFont)
          val runWidth = measured(piece.text.substring(from, until), advances, measureFont)
          surface.pixels.fillPixelRect(
            math.round(left).toInt,
            ruleY,
            math.max(1, math.round(runWidth).toInt),
            ruleHeight,
            colour
          )
        }
      else
        surface.setForegroundColor(colour)
        surface.enableStyle(MatchStyle)
        eachMatchedRun(matches, shown) { (from, until) =>
          CharacterRenderer.renderStringPlain(surface, x + column + from, lineY, piece.text.substring(from, until))
        }
        surface.disableStyle(MatchStyle)
      if bold then surface.disableStyle(theme.focusStyle)
    }

    if shape == ListRowShape.TwoLine then
      surface.setForegroundColor(rowForeground)
      surface.setBackgroundColor(rowBackground)
      // The glyph pass is shifted in by the text inset; the clear is the row's background, so it starts at the row.
      // Every cell row below the first is cleared: the row painter clears only that first one. Pixels take one fill;
      // a grid, whose two-line rows are 2 cells, blanks its second line with spaces.
      surface.pixels.withPixelTranslation(-textInsetPx, 0.0) {
        if measuring then
          surface.pixels.fillPixelRect(
            cellMetrics.toPixelX(x),
            firstLine + cellMetrics.lineHeight,
            width * cellMetrics.charWidth,
            heightPx - cellMetrics.lineHeight,
            rowBackground
          )
        else
          surface.text.withLogicalPixelRow(y + 1, firstLine + cellMetrics.lineHeight) {
            CharacterRenderer.renderStringPlain(surface, x, y + 1, " " * width)
          }
      }

    val onSelection = Option.when(selected)(mutedOnSelection(theme, rowBackground))
    def shown(segment: OverlaySegment): OverlaySegment =
      onSelection
        .filter(_ => segment.tone == OverlayTone.Muted && segment.foregroundColor.isEmpty)
        .fold(segment)(color => segment.copy(foregroundColor = Some(color)))

    placement.title.foreach(draw(_, shown(parts.title), bold = selected))
    if parts.titleMatches.nonEmpty then
      placement.title.foreach(underlineTitle(_, shown(parts.title), parts.titleMatches, bold = selected))
    placement.description.zip(parts.description).foreach((piece, segment) => draw(piece, shown(segment), bold = false))
    placement.trailing.zip(parts.trailing).foreach((piece, segment) => draw(piece, shown(segment), bold = false))

  /** Muted text on a selected row: the theme's muted colour reads too faintly on the selection, so it is the
    * selection's own foreground, blended toward muted only as far as it keeps 4.5:1 against `background`.
    */
  def mutedOnSelection(theme: Theme, background: RenderColor): RenderColor =
    val foreground = theme.selection.foreground
    (10 to 0 by -1).iterator
      .map(step => foreground.blendToward(theme.muted, step / 10.0))
      .find(Theme.contrastRatio(_, background) >= MinimumContrast)
      .getOrElse(foreground)

  private val MinimumContrast = 4.5

  private val MatchContrast = 3.0
  private val MatchStyle    = TextStyle(isUnderlined = true)

  /** The accent, unless it is too faint on a selected row's background; then the selection's own foreground. */
  private def matchColour(theme: Theme, background: RenderColor, selected: Boolean): RenderColor =
    if selected && Theme.contrastRatio(theme.accent, background) < MatchContrast then theme.selection.foreground
    else theme.accent

  /** Each run of neighbouring indices below `shown`, as a half-open range: 0, 1, 5, 6 is [0, 2) then [5, 7). The
    * indices are ascending, as [[com.serenity.command.CommandRunnerSearch.matchedIndices]] gives them.
    */
  private inline def eachMatchedRun(indices: Vector[Int], shown: Int)(inline paint: (Int, Int) => Unit): Unit =
    @tailrec def from(start: Int): Unit =
      if start < indices.length && indices(start) < shown then
        @tailrec def end(at: Int): Int =
          if at + 1 < indices.length && indices(at + 1) == indices(at) + 1 && indices(at + 1) < shown then end(at + 1)
          else at
        val last = end(start)
        paint(indices(start), indices(last) + 1)
        from(last + 1)
    from(0)

  private def measured(text: String, advances: MeasuredTextAdvances, font: FontSpec): Double =
    if text.isEmpty then 0.0 else advances.advanceOf(text, font).toDouble
