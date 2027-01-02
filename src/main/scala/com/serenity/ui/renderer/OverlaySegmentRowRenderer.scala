package com.serenity.ui.renderer

import scala.annotation.tailrec

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{TextStyle, Theme}

/** Paints the segment-oriented [[OverlayRowLayout]] variants -- `Distributed`, `Split`, and `Plain`'s inline-segment
  * path -- extracted from [[TextOverlayRenderer]] alongside [[OverlayColumnRowRenderer]] to keep each row-layout family
  * in one place.
  */
object OverlaySegmentRowRenderer:

  private val MnemonicStyle = TextStyle(isUnderlined = true)

  /** The foreground a tone paints in, or `None` for the surface's own default. */
  def toneForeground(tone: OverlayTone, theme: Theme): Option[RenderColor] =
    tone match
      case OverlayTone.Normal       => None
      case OverlayTone.Muted        => Some(theme.muted)
      case OverlayTone.Error        => Some(theme.error.foreground)
      case OverlayTone.Accent       => Some(theme.accent)
      case OverlayTone.Level(level) => Some(NoticeTinting.hue(theme, level))

  /** The background a tone paints in, or `None` for the surface's own default. */
  def toneBackground(tone: OverlayTone, theme: Theme): Option[RenderColor] =
    tone match
      case OverlayTone.Error => Some(theme.error.background)
      case OverlayTone.Normal | OverlayTone.Muted | OverlayTone.Accent | OverlayTone.Level(_) => None

  def renderDistributedRow(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec,
    cellWidthPx: Int = 0,
    advances: Option[MeasuredTextAdvances] = None,
    cellMetrics: Option[CellMetrics] = None
  ): Unit =
    val segments = row.segments
    if segments.isEmpty then CharacterRenderer.renderStringPlain(surface, x, y, row.plainText.take(width))
    else if segments.exists(_.allocatedWidth.nonEmpty) then
      renderCompactDistributedRow(
        surface,
        x,
        y,
        width,
        row,
        theme,
        defaultForeground,
        defaultBackground,
        font,
        cellWidthPx,
        advances,
        cellMetrics
      )
    else
      val baseCellWidth = width / segments.length
      val remainder     = width % segments.length

      val _ = segments.zipWithIndex.foldLeft(x) {
        case (cursorX, (segment, index)) =>
          val cellWidth = baseCellWidth + (if index < remainder then 1 else 0)
          renderSegmentCell(
            surface,
            cursorX,
            y,
            cellWidth,
            segment,
            theme,
            defaultForeground,
            defaultBackground,
            font
          )
          cursorX + cellWidth
      }
      ()

  def renderCompactDistributedRow(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec,
    cellWidthPx: Int = 0,
    advances: Option[MeasuredTextAdvances] = None,
    cellMetrics: Option[CellMetrics] = None
  ): Unit =
    val segments = row.segments
    if segments.isEmpty then CharacterRenderer.renderStringPlain(surface, x, y, row.plainText.take(width))
    else
      val startX = x + row.leadingPadding.max(0).min(width)
      val _ = segments.zipWithIndex.foldLeft(startX) {
        case (cursorX, (segment, index)) =>
          val remainingWidth = (x + width - cursorX).max(0)
          val cellWidth      = segment.allocatedWidth.getOrElse(0).min(remainingWidth)
          renderSegmentCell(
            surface,
            cursorX,
            y,
            cellWidth,
            segment,
            theme,
            defaultForeground,
            defaultBackground,
            font,
            highlightRadiusPx = if segment.selected then row.segmentHighlightRadiusPx else 0,
            glyphInsetPx = row.segmentInsetPx,
            cellWidthPx = cellWidthPx,
            advances = advances
          )
          val afterCell = cursorX + cellWidth
          val afterSeparator =
            if segment.trailingSeparator && afterCell < x + width then
              renderSeparator(surface, afterCell, y, defaultForeground, defaultBackground, cellMetrics)
              afterCell + 1
            else afterCell
          if index < segments.length - 1 && afterSeparator < x + width then afterSeparator + 1
          else afterSeparator
      }
      ()

  /** The separator between two tabs. On a pixel surface it is a bar drawn as pixels, so it is the same on every
    * renderer: the glyph `│` came out as a missing-glyph box on the former AWT renderer wherever the UI font has no
    * U+2502, and as a thinner bar on Skia, which falls back to another font. A cell grid has only the glyph.
    */
  private def renderSeparator(
    surface: RenderSurface,
    x: Int,
    y: Int,
    foreground: RenderColor,
    background: RenderColor,
    cellMetrics: Option[CellMetrics]
  ): Unit =
    surface.setForegroundColor(foreground)
    surface.setBackgroundColor(background)
    cellMetrics.filter(_ => surface.addressesPixels) match
      case Some(metrics) =>
        surface.fillRect(x, y, 1, 1, ' ')
        val thicknessPx = math.max(1, metrics.lineHeight / 16)
        val heightPx    = metrics.lineHeight * 4 / 5
        surface.pixels.fillPixelRect(
          metrics.toPixelX(x) + (metrics.charWidth - thicknessPx) / 2,
          metrics.toPixelY(y) + (metrics.lineHeight - heightPx) / 2,
          thicknessPx,
          heightPx,
          foreground
        )
      case None => CharacterRenderer.renderChar(surface, x, y, '│')

  def renderSplitRow(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec,
    measure: Option[RowMeasure] = None
  ): Unit =
    row.segments match
      case left :: rightSegments if rightSegments.nonEmpty =>
        if row.cursorColumn.nonEmpty then
          renderEditableSplitRow(
            surface,
            x,
            y,
            width,
            left,
            rightSegments,
            theme,
            defaultForeground,
            defaultBackground,
            font
          )
        else
          val rightTexts      = rightSegments.map(_.text)
          val rightGroupText  = rightTexts.mkString(" ")
          val rightGroupWidth = math.min(width, rightGroupText.length)
          val leftMaxWidth    = math.max(0, width - rightGroupWidth - 1)
          val leftText        = left.text.take(leftMaxWidth)

          renderSegmentText(
            surface,
            x,
            y,
            leftText.length,
            leftText,
            left,
            theme,
            defaultForeground,
            defaultBackground,
            font,
            measure
          )

          val rightStartX = x + math.max(0, width - rightGroupWidth)
          // The row's text is shifted right by the inset; its last part keeps the same margin from the right edge.
          def rightGroup(): Unit = rightSegments.foldLeft(rightStartX) { (cursorX, segment) =>
            val text = segment.text.take(math.max(0, x + width - cursorX))
            renderSegmentText(
              surface,
              cursorX,
              y,
              text.length,
              text,
              segment,
              theme,
              defaultForeground,
              defaultBackground,
              font
            )
            cursorX + text.length + 1
          }: Unit
          measure match
            case Some(m) if row.endsByPixel && rightSegments.forall(isPlainText) =>
              renderMeasuredTail(surface, x + width, rightSegments, theme, defaultForeground, defaultBackground, m)
            case Some(m) if m.insetPx > 0 =>
              surface.pixels.withPixelTranslation(-2 * m.insetPx, 0.0)(rightGroup())
            case _ => rightGroup()
      case _ =>
        CharacterRenderer.renderStringPlain(surface, x, y, row.plainText.take(width))

  private def isPlainText(segment: OverlaySegment): Boolean =
    segment.inlineIcon.isEmpty && segment.fontFamily.isEmpty && !segment.italic && segment.mnemonic.isEmpty

  /** The segments from the right edge leftwards, each as wide as it is, so that the last ends at the edge. */
  private def renderMeasuredTail(
    surface: RenderSurface,
    right: Int,
    segments: List[OverlaySegment],
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    m: RowMeasure
  ): Unit =
    val _ = segments.foldRight(m.cells.toPixelX(right) - 2 * m.insetPx) { (segment, rightPx) =>
      val widthPx = m.advances.advanceOf(segment.text, m.font)
      val leftPx  = rightPx - widthPx
      setSegmentColours(surface, segment, theme, defaultForeground, defaultBackground)
      surface.text.drawRunPx(leftPx.toFloat, m.topPx, widthPx, m.cells.lineHeight, m.baselinePx, segment.text)
      leftPx - m.cells.charWidth
    }

  def renderEditableSplitRow(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    left: OverlaySegment,
    rightSegments: List[OverlaySegment],
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec
  ): Unit =
    val leftText = left.text.take(width)
    renderSegmentText(
      surface,
      x,
      y,
      leftText.length,
      leftText,
      left,
      theme,
      defaultForeground,
      defaultBackground,
      font
    )

    val firstRightX = x + leftText.length + 1
    val _ = rightSegments.foldLeft(firstRightX) { (cursorX, segment) =>
      val remainingWidth = math.max(0, x + width - cursorX)
      val text           = segment.text.take(remainingWidth)
      renderSegmentText(
        surface,
        cursorX,
        y,
        text.length,
        text,
        segment,
        theme,
        defaultForeground,
        defaultBackground,
        font
      )
      cursorX + text.length + 1
    }

  def renderInlineSegments(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec
  ): Unit =
    renderCellInlineSegments(surface, x, y, width, row, theme, defaultForeground, defaultBackground, font)

  private def renderCellInlineSegments(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec
  ): Unit =
    val rightEdge = x + width
    row.segments.zip(OverlaySegment.starts(row.segments)).foreach { (segment, start) =>
      val cursorX = math.min(rightEdge, x + start)
      val text    = segment.text.take(rightEdge - cursorX)
      renderSegmentText(
        surface,
        cursorX,
        y,
        text.length,
        text,
        segment,
        theme,
        defaultForeground,
        defaultBackground,
        font
      )
    }

  /** Each segment one measured space after the measured end of the one before, the spacing the row's own text and its
    * measured caret have, cut by pixels at the row's right edge. A segment's background fills as many cells as it has
    * characters, past its narrower glyphs, so each segment is clipped to its own measured width.
    */
  def renderMeasuredInlineSegments(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec,
    advances: MeasuredTextAdvances,
    cellMetrics: CellMetrics,
    rowTopPx: Int,
    measure: Option[RowMeasure] = None,
    rowHeightPx: Option[Int] = None
  ): Unit =
    val heightPx = rowHeightPx.getOrElse(cellMetrics.lineHeight)
    val cellPx   = cellMetrics.charWidth.toDouble
    val rightPx  = width * cellPx
    val leftPx   = cellMetrics.toPixelX(x)
    val spacePx  = advances.advanceOf(" ", font).toDouble
    val padPx    = spacePx / 2
    @tailrec def paintFrom(segments: List[OverlaySegment], offsetPx: Double): Unit =
      segments match
        case Nil => ()
        case segment :: rest =>
          val text   = fittingPrefix(segment.text, rightPx - offsetPx, font, advances)
          val textPx = advances.advanceOf(text, font).toDouble
          if text.nonEmpty then
            val column = math.floor(offsetPx / cellPx).toInt
            def paint(): Unit =
              surface.pixels.withPixelTranslation(offsetPx - column * cellPx, 0.0) {
                renderSegmentText(
                  surface,
                  x + column,
                  y,
                  text.length,
                  text,
                  segment,
                  theme,
                  defaultForeground,
                  defaultBackground,
                  font,
                  measure
                )
              }
            // The segment's box: its glyphs and half a measured space either side, so neighbouring selected
            // segments meet and a highlight keeps a margin round its text.
            val padLeftPx  = if segment.joined then 0.0 else padPx
            val padRightPx = if rest.headOption.exists(_.joined) then 0.0 else padPx
            val boxLeftPx  = leftPx + math.floor(math.max(0.0, offsetPx - padLeftPx)).toInt
            val boxRightPx = leftPx + math.ceil(math.min(rightPx, offsetPx + textPx + padRightPx)).toInt
            val boxColor   = segmentBackground(segment, theme, defaultBackground)
            def paintBox(): Unit =
              if boxColor != defaultBackground then
                surface.pixels.fillPixelRect(
                  boxLeftPx,
                  rowTopPx,
                  boxRightPx - boxLeftPx,
                  heightPx,
                  boxColor
                )
              paint()
            surface.panelOutlines match
              case Some(outlines) =>
                outlines.withPixelClip(boxLeftPx, rowTopPx, boxRightPx - boxLeftPx, heightPx)(
                  paintBox()
                )
              case None => paintBox()
          val gapPx = if rest.headOption.exists(_.joined) then 0.0 else spacePx
          paintFrom(rest, offsetPx + textPx + gapPx)
    if cellPx > 0 then paintFrom(row.segments, 0.0)

  private def segmentBackground(segment: OverlaySegment, theme: Theme, defaultBackground: RenderColor): RenderColor =
    segment.backgroundColor
      .map(_.withAlpha(defaultBackground.alpha))
      .getOrElse(
        if segment.selected then theme.selection.background.withAlpha(defaultBackground.alpha)
        else toneBackground(segment.tone, theme).fold(defaultBackground)(_.withAlpha(defaultBackground.alpha))
      )

  /** The longest start of `text` whose measured width fits `roomPx`. */
  private[renderer] def fittingPrefix(
    text: String,
    roomPx: Double,
    font: FontSpec,
    advances: MeasuredTextAdvances
  ): String =
    def fits(length: Int): Boolean = advances.advanceOf(text.substring(0, length), font) <= roomPx
    @tailrec def longest(fitting: Int, tooLong: Int): Int =
      if tooLong - fitting <= 1 then fitting
      else
        val middle = (fitting + tooLong) / 2
        if fits(middle) then longest(middle, tooLong) else longest(fitting, middle)
    if roomPx <= 0 then ""
    else if fits(text.length) then text
    else text.substring(0, longest(0, text.length))

  def renderSegmentCell(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    segment: OverlaySegment,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec,
    highlightRadiusPx: Int = 0,
    glyphInsetPx: Double = 0.0,
    cellWidthPx: Int = 0,
    advances: Option[MeasuredTextAdvances] = None
  ): Unit =
    val iconWidth = segment.inlineIcon.map(_.length).getOrElse(0).min(width)
    val iconGap   = if iconWidth > 0 && width > iconWidth && segment.text.nonEmpty then 1 else 0
    // A title that says where it starts and how much room it has is left-aligned and, where the surface can measure
    // text, cut by pixels to that room, so what the layout counted in cells can never run into the cells that follow.
    val text = segment.titleFit match
      case Some(fit) =>
        SegmentTextFit.fit(
          segment.text,
          fit,
          font,
          advances.filter(_ => surface.text.measuresText),
          cellWidthPx,
          glyphInsetPx
        )
      case None => segment.text.take(math.max(0, width - iconWidth - iconGap))
    val renderWidth = iconWidth + iconGap + text.length
    val renderX = segment.titleFit match
      case Some(fit) => x + fit.insetCells
      case None      => x + math.max(0, (width - renderWidth) / 2)
    // Cells count characters and a proportional font does not, so the text is moved right by what the cell has left
    // over once it is measured. On a cell grid the text fills its cells and there is nothing to move.
    val rightShiftPx: Double =
      if !segment.rightAligned || cellWidthPx <= 0 then 0.0
      else
        advances
          .filter(_ => surface.text.measuresText)
          .fold(0.0)(measured => math.max(0.0, width * cellWidthPx - measured.advanceOf(text, font).toDouble))
    def paintText(): Unit =
      def paint(): Unit =
        renderSegmentText(
          surface,
          renderX,
          y,
          renderWidth,
          text,
          segment,
          theme,
          defaultForeground,
          defaultBackground,
          font
        )
      if rightShiftPx > 0.0 then surface.pixels.withPixelTranslation(rightShiftPx, 0.0)(paint()) else paint()
    // A selected tab in a rounded strip is a pill over its whole cell, so its fill and its title's own square fill
    // are cut to the same arcs. The glyph pass is shifted right by the text inset, and the cell is not: the pill is
    // drawn back at the cell's true edges and only the text is moved in.
    surface.panelOutlines.filter(_ => highlightRadiusPx > 0) match
      case Some(outlines) =>
        val pill = segment.backgroundColor
          .getOrElse(theme.selection.background)
          .withAlpha(defaultBackground.alpha)
        surface.pixels.withPixelTranslation(-glyphInsetPx, 0.0) {
          outlines.withRoundRectClip(x, y, width, 1, RoundedCorners.All, highlightRadiusPx) {
            val _ = outlines.fillRoundRect(x, y, width, 1, RoundedCorners.All, highlightRadiusPx, pill)
            surface.pixels.withPixelTranslation(glyphInsetPx, 0.0)(paintText())
          }
        }
      case None => paintText()

  def renderSegmentText(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    segmentText: String,
    segment: OverlaySegment,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor,
    font: FontSpec,
    measure: Option[RowMeasure] = None
  ): Unit =
    if width > 0 then
      setSegmentColours(surface, segment, theme, defaultForeground, defaultBackground)
      val inlineIcon = segment.inlineIcon.filter(_ => width > 0)
      inlineIcon.foreach { icon =>
        segment.inlineIconFontFamily.foreach(family => surface.text.setFont(font.inFamily(family)))
        CharacterRenderer.renderStringPlain(surface, x, y, icon.take(width))
        if segment.inlineIconFontFamily.nonEmpty then surface.text.setFont(font)
      }
      val iconWidth = inlineIcon.map(_.length.min(width)).getOrElse(0)
      val iconGap   = if iconWidth > 0 && width > iconWidth && segmentText.nonEmpty then 1 else 0
      val familyFont =
        segment.fontFamily.fold(font)(font.inFamily(_))
      val textFont = if segment.italic then familyFont.italicised else familyFont
      if textFont ne font then surface.text.setFont(textFont)
      val shownText = segmentText.take(math.max(0, width - iconWidth - iconGap))
      CharacterRenderer.renderStringPlain(surface, x + iconWidth + iconGap, y, shownText)
      segment.mnemonic.filter(shownText.indices.contains).foreach { at =>
        renderMnemonic(surface, x + iconWidth + iconGap, y, shownText, at, measure)
      }
      if textFont ne font then surface.text.setFont(font)

  private def setSegmentColours(
    surface: RenderSurface,
    segment: OverlaySegment,
    theme: Theme,
    defaultForeground: RenderColor,
    defaultBackground: RenderColor
  ): Unit =
    surface.setForegroundColor(
      segment.foregroundColor
        .map(_.withAlpha(defaultForeground.alpha))
        .getOrElse(
          if segment.selected then theme.selection.foreground.withAlpha(defaultForeground.alpha)
          else toneForeground(segment.tone, theme).fold(defaultForeground)(_.withAlpha(defaultForeground.alpha))
        )
    )
    surface.setBackgroundColor(segmentBackground(segment, theme, defaultBackground))

  /** The letter again, underlined, over itself. A grid has it `at` cells in; measured text has it where the letters
    * before it end, and as wide as it is, so the row's background does not cover its neighbours.
    */
  private def renderMnemonic(
    surface: RenderSurface,
    x: Int,
    y: Int,
    text: String,
    at: Int,
    measure: Option[RowMeasure]
  ): Unit =
    surface.enableStyle(MnemonicStyle)
    measure match
      case Some(m) =>
        val leftPx  = m.advances.advanceOf(text.substring(0, at), m.font)
        val rightPx = m.advances.advanceOf(text.substring(0, at + 1), m.font)
        surface.text.drawRunPx(
          m.cells.toPixelX(x) + leftPx,
          m.topPx,
          rightPx - leftPx,
          m.cells.lineHeight,
          m.baselinePx,
          text.substring(at, at + 1)
        )
      case None => CharacterRenderer.renderStringPlain(surface, x + at, y, text.substring(at, at + 1))
    surface.disableStyle(MnemonicStyle)
