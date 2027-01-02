package com.serenity.ui.renderer

import com.serenity.config.{AppConfig, PanelTitleStyle}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{
  CellMetrics,
  ChromeElement,
  CornerRounding,
  ListRowLayout,
  OverlayTone,
  ResolvedSurfaceComposition,
  RoundedCorners,
  SurfacePaintBox,
  SurfacePaintLayout,
  ViewportSize
}
import com.serenity.ui.theme.{TextStyle, Theme}

object PinnedPanelRenderer:

  /** What a surface that draws proportional text needs to set a panel's rows as runs of letters rather than one letter
    * to a cell: the font they are drawn in and the cache of its measured advances.
    */
  final case class PanelTextMeasure(font: FontSpec, advances: MeasuredTextAdvances)

  def render(
    surface: RenderSurface,
    panel: TextPanelView,
    theme: Theme,
    config: AppConfig,
    cellMetrics: CellMetrics,
    window: ViewportSize = CornerRounding.UnboundedWindow,
    measure: Option[PanelTextMeasure] = None
  ): Unit =
    val rect            = panel.rect
    val panelBackground = theme.panel.background
    val corners =
      CornerRounding.corners(
        ChromeElement.DockedPanel,
        rect,
        window,
        config.dockedCornerStyle,
        config.paneHeaderCorners
      )

    surface.setForegroundColor(theme.panel.foreground)
    surface.setBackgroundColor(panelBackground)
    val fill = () => for y <- rect.y until rect.bottom do surface.putString(rect.x, y, " " * rect.width)
    val roundedFill = surface.panelOutlines.exists(
      _.fillRoundRect(rect.x, rect.y, rect.width, rect.height, corners, config.scaledUiCornerRadiusPx, panelBackground)
    )
    if !roundedFill then fill()

    val textInsetPx = SurfaceTextInset.px(config)
    drawBorder(surface, panel, theme, config, corners)
    drawTitle(surface, panel, theme, config.interfaceConfig.panelTitleStyle, cellMetrics, textInsetPx, measure)
    drawComposition(surface, panel.composition, theme, panelBackground, cellMetrics, textInsetPx, measure)

    surface.setForegroundColor(theme.foreground)
    surface.setBackgroundColor(theme.background)

  private def drawBorder(
    surface: RenderSurface,
    panel: TextPanelView,
    theme: Theme,
    config: AppConfig,
    corners: RoundedCorners
  ): Unit =
    val rect = panel.rect
    if rect.width >= 2 && rect.height >= 2 then
      surface.panelOutlines.foreach(
        _.strokeRoundRect(
          rect.x,
          rect.y,
          rect.width,
          rect.height,
          corners,
          config.scaledUiCornerRadiusPx,
          theme.border,
          config.scaledUiOutlineThicknessPx
        )
      )

  private def drawTitle(
    surface: RenderSurface,
    panel: TextPanelView,
    theme: Theme,
    style: PanelTitleStyle,
    cellMetrics: CellMetrics,
    textInsetPx: Double,
    measure: Option[PanelTextMeasure]
  ): Unit =
    val titleRect    = panel.titleRect
    val isBold       = style == PanelTitleStyle.Bold
    val titleMeasure = measure.map(m => if isBold then m.copy(font = m.font.copy(bold = true)) else m)
    // The title sits on the frame's top edge, so it is not padded out: padding would blank the rest of that edge.
    val title = measuring(surface, titleMeasure) match
      case Some(m) =>
        val roomPx = textRoomPx(titleRect.width, cellMetrics, textInsetPx).toDouble
        ListRowLayout.fit(panel.title, roomPx, m.advances.advanceOf(_, m.font).toDouble)
      case None => ListRowLayout.fit(panel.title, titleRect.width.toDouble, _.length.toDouble)
    if titleRect.width > 0 then
      if isBold then surface.enableStyle(TextStyle.bold)
      surface.pixels.withPixelTranslation(textInsetPx, 0.0) {
        renderText(
          surface,
          titleRect.x,
          titleRect.y,
          titleRect.width,
          title,
          theme.panel.foreground,
          cellMetrics,
          textInsetPx,
          titleMeasure
        )
      }
      if isBold then surface.disableStyle(TextStyle.bold)

  /** Paints a panel's composed plan -- box rects are already whole-cell granular (built from the same integer
    * content-rect coordinates `contentRowSlotsFor` uses), so no font-metric or sub-cell mapping is needed, unlike
    * `TextOverlayRenderer.drawComposition`'s pixel-measured floating layout.
    */
  private def drawComposition(
    surface: RenderSurface,
    composition: ResolvedSurfaceComposition,
    theme: Theme,
    panelBackground: RenderColor,
    cellMetrics: CellMetrics,
    textInsetPx: Double,
    measure: Option[PanelTextMeasure]
  ): Unit =
    composition.paintBoxes.foreach { box =>
      box.text.foreach { text =>
        val x      = math.round(box.rect.x).toInt
        val y      = math.round(box.rect.y).toInt
        val width  = math.round(box.rect.width).toInt
        val padded = text.take(width).padTo(width, ' ')
        val (foreground, background) =
          if box.selected then (theme.selection.foreground, theme.selection.background)
          else
            (
              OverlaySegmentRowRenderer.toneForeground(box.tone, theme).getOrElse(theme.panel.foreground),
              OverlaySegmentRowRenderer.toneBackground(box.tone, theme).getOrElse(panelBackground)
            )
        surface.setForegroundColor(foreground)
        surface.setBackgroundColor(background)
        if box.selected then surface.enableStyle(theme.focusStyle)
        if box.selected || (measure.nonEmpty && background != panelBackground) then
          fillRowBackground(surface, cellMetrics, x, y, width, background)
        surface.pixels.withPixelTranslation(textInsetPx, 0.0) {
          if box.segments.isEmpty then
            renderText(surface, x, y, width, padded, foreground, cellMetrics, textInsetPx, measure)
          else
            val pen = penFor(surface, x, y, width, box.selected, theme, cellMetrics, textInsetPx, measure)
            drawSegments(pen, box, theme, foreground, background)
        }
        if box.selected then surface.disableStyle(theme.focusStyle)
      }
    }

  /** How a row's pieces are set side by side, in the unit it is drawn in: cells, or pixels where text is measured.
    * `room` is what a name can take and `end` where a piece at the right edge stops, as far in as the name starts.
    */
  final private case class RowPen(
      room: Double,
      end: Double,
      gap: Double,
      widthOf: String => Double,
      fit: (String, Double) => String,
      draw: (String, Double, RenderColor, RenderColor) => Unit
  )

  private def penFor(
    surface: RenderSurface,
    x: Int,
    y: Int,
    widthCells: Int,
    selected: Boolean,
    theme: Theme,
    cellMetrics: CellMetrics,
    textInsetPx: Double,
    measure: Option[PanelTextMeasure]
  ): RowPen =
    measuring(surface, measure) match
      case Some(plain) =>
        val m = if selected && theme.focusStyle.isBold then plain.copy(font = plain.font.copy(bold = true)) else plain
        val room = textRoomPx(widthCells, cellMetrics, textInsetPx)
        val left = cellMetrics.toPixelX(x)
        RowPen(
          room = room,
          end = room - textInsetPx,
          gap = cellMetrics.charWidth,
          widthOf = m.advances.advanceOf(_, m.font).toDouble,
          fit = (text, roomPx) => fitting(text, roomPx.toInt, m),
          draw = (text, atPx, foreground, background) =>
            surface.setForegroundColor(foreground)
            surface.setBackgroundColor(background)
            if background != theme.panel.background && !selected then
              surface.pixels.fillPixelRect(
                math.floor(left + atPx).toInt,
                cellMetrics.toPixelY(y),
                math.ceil(m.advances.advanceOf(text, m.font)).toInt,
                cellMetrics.lineHeight,
                background
              )
            drawRun(surface, (left + atPx).toFloat, y, text, cellMetrics, m)
        )
      case None =>
        surface.putString(x, y, " " * widthCells)
        RowPen(
          room = widthCells,
          end = widthCells,
          gap = 1,
          widthOf = _.length.toDouble,
          fit = (text, roomCells) => text.take(roomCells.toInt),
          draw = (text, atCells, foreground, background) =>
            surface.setForegroundColor(foreground)
            surface.setBackgroundColor(background)
            text.zipWithIndex.foreach((char, index) =>
              CharacterRenderer.renderChar(surface, x + atCells.toInt + index, y, char)
            )
        )

  /** The row's pieces one right after another, each in its tone; the last of a split row stands at the right edge, or
    * is left out where the name leaves no room for it, since a number cut short would be a wrong one.
    */
  private def drawSegments(
    pen: RowPen,
    box: SurfacePaintBox,
    theme: Theme,
    foreground: RenderColor,
    background: RenderColor
  ): Unit =
    def draw(text: String, at: Double, tone: OverlayTone): Unit =
      if text.nonEmpty then
        if box.selected then pen.draw(text, at, foreground, background)
        else
          pen.draw(
            text,
            at,
            OverlaySegmentRowRenderer.toneForeground(tone, theme).getOrElse(foreground),
            OverlaySegmentRowRenderer.toneBackground(tone, theme).getOrElse(background)
          )
    val (named, atEnd) = box.segments match
      case name :: last :: Nil if box.layout == SurfacePaintLayout.Split => (List(name), Some(last))
      case all                                                           => (all, None)
    val namedEnd = named.foldLeft(0.0) { (at, segment) =>
      draw(pen.fit(segment.text, math.max(0.0, pen.room - at)), at, segment.tone)
      at + pen.widthOf(segment.text)
    }
    atEnd.foreach { segment =>
      val start = pen.end - pen.widthOf(segment.text)
      if start >= namedEnd + pen.gap then draw(segment.text, start, segment.tone)
    }

  /** Fills one row's full content width with `color`, at its true (un-inset) position -- called only for a selected
    * row/box, ahead of its glyphs drawing shifted by `textInsetPx`. Every other row already gets this from `render`'s
    * own full-panel blank, which already paints the unselected panel background; a selected row needs its own fill
    * because that blank predates knowing which row is selected.
    */
  private def fillRowBackground(
    surface: RenderSurface,
    cellMetrics: CellMetrics,
    x: Int,
    y: Int,
    width: Int,
    color: RenderColor
  ): Unit =
    val leftPx  = cellMetrics.toPixelX(x)
    val rightPx = cellMetrics.toPixelX(x + width)
    surface.pixels.fillPixelRect(
      leftPx,
      cellMetrics.toPixelY(y),
      rightPx - leftPx,
      cellMetrics.lineHeight,
      color
    )

  /** On a surface that can measure text the row is one run of letters at its natural widths, cut at the last letter
    * that fits the row; a letter to a cell would leave gaps inside words and let a wide letter's cell wipe the one
    * before it. A cell-grid surface, which has no proportional text, still sets a letter to a cell.
    */
  private def renderText(
    surface: RenderSurface,
    x: Int,
    y: Int,
    widthCells: Int,
    text: String,
    foreground: RenderColor,
    cellMetrics: CellMetrics,
    textInsetPx: Double,
    measure: Option[PanelTextMeasure]
  ): Unit =
    surface.setForegroundColor(foreground)
    measuring(surface, measure) match
      case Some(m) =>
        val availablePx = textRoomPx(widthCells, cellMetrics, textInsetPx)
        val fitted      = fitting(text.stripTrailing(), availablePx, m)
        if fitted.nonEmpty then drawRun(surface, cellMetrics.toPixelX(x).toFloat, y, fitted, cellMetrics, m)
      case None =>
        text.zipWithIndex.foreach((char, index) => CharacterRenderer.renderChar(surface, x + index, y, char))

  private def drawRun(
    surface: RenderSurface,
    leftPx: Float,
    y: Int,
    text: String,
    cellMetrics: CellMetrics,
    m: PanelTextMeasure
  ): Unit =
    surface.text.drawRunPx(
      leftPx,
      cellMetrics.toPixelY(y),
      m.advances.advanceOf(text, m.font).max(1.0f),
      cellMetrics.lineHeight,
      m.advances.rows.baselinePx(m.font, cellMetrics.lineHeight, cellMetrics.ascent),
      text
    )

  /** `measure`, unless `surface` is a terminal, which has no font render context and draws cells, not measured runs. */
  private def measuring(surface: RenderSurface, measure: Option[PanelTextMeasure]): Option[PanelTextMeasure] =
    measure.filter(_ => surface.text.measuresText)

  private def textRoomPx(widthCells: Int, cellMetrics: CellMetrics, textInsetPx: Double): Int =
    (widthCells * cellMetrics.charWidth - math.round(textInsetPx).toInt).max(1)

  /** The longest start of `text` whose width is at most `availablePx`. */
  private def fitting(
    text: String,
    availablePx: Int,
    measure: PanelTextMeasure
  ): String =
    def width(length: Int): Float = measure.advances.advanceOf(text.take(length), measure.font)
    if width(text.length) <= availablePx then text
    else
      @annotation.tailrec
      def search(low: Int, high: Int): Int =
        if low >= high then low
        else
          val middle = (low + high + 1) / 2
          if width(middle) <= availablePx then search(middle, high) else search(low, middle - 1)
      text.take(search(0, text.length))
