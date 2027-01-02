package com.serenity.ui.renderer

import com.serenity.config.{AppConfig, HotkeyAction, HotkeyConfig, StartPageStyle, label}
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme

/** Content painted when a pane has no real buffer content to show: the empty-document/welcome filler inside an editor
  * pane, and the full-screen startup page shown before any buffer is open.
  */
object RendererStartPage:

  def renderEmptyPane(rect: LayoutRect, theme: Theme, context: RenderContext): Unit =
    val textMetrics  = context.caches.cellMetricsOf(context.textFont)
    val lineHeightPx = math.max(context.cellMetrics.lineHeight, textMetrics.lineHeight)
    val yPx          = centeredBlockTopPx(rect, context.cellMetrics, 1, lineHeightPx)
    context.surface.text.setFont(context.textFont)
    context.surface.setForegroundColor(theme.foreground)
    context.surface.setBackgroundColor(theme.background)
    renderAlignedTextLine(
      surface = context.surface,
      line = "Empty document — start typing",
      rect = rect,
      yPx = yPx,
      font = context.textFont,
      cellMetrics = context.cellMetrics,
      textMetrics = textMetrics,
      measurer = context.textMeasurer
    )

  def welcomeLines(hotkeys: HotkeyConfig, osName: String): List[String] =
    val paletteHint = hotkeys
      .bindingsFor(HotkeyAction.ToggleCommandRunner)
      .headOption
      .map(trigger => s"Press ${trigger.label(osName)} for command palette")
    List("Welcome to Serenity!", "", "Start typing to edit text.") ++ paletteHint.toList.flatMap(List("", _))

  def renderWelcomeText(
    rect: LayoutRect,
    theme: Theme,
    context: RenderContext,
    config: AppConfig,
    osName: String = System.getProperty("os.name", "")
  ): Unit =
    val lines = welcomeLines(config.inputConfig.hotkeyConfig, osName)

    val textMetrics  = context.caches.cellMetricsOf(context.textFont)
    val lineHeightPx = math.max(context.cellMetrics.lineHeight, textMetrics.lineHeight)
    val startYPx     = centeredBlockTopPx(rect, context.cellMetrics, lines.length, lineHeightPx)

    context.surface.text.setFont(context.textFont)
    context.surface.setForegroundColor(theme.muted)
    context.surface.setBackgroundColor(theme.background)

    lines.zipWithIndex.foreach {
      case (line, index) =>
        renderAlignedTextLine(
          surface = context.surface,
          line = line,
          rect = rect,
          yPx = startYPx + (index * lineHeightPx),
          font = context.textFont,
          cellMetrics = context.cellMetrics,
          textMetrics = textMetrics,
          measurer = context.textMeasurer
        )
    }

  private def renderAlignedTextLine(
    surface: RenderSurface,
    line: String,
    rect: LayoutRect,
    yPx: Int,
    font: FontSpec,
    cellMetrics: CellMetrics,
    textMetrics: CellMetrics,
    measurer: Option[TextMeasurer]
  ): Unit =
    val lineHeightPx     = math.max(cellMetrics.lineHeight, textMetrics.lineHeight)
    val viewportHeightPx = surface.viewportHeight * cellMetrics.lineHeight
    if yPx + lineHeightPx > 0 && yPx < viewportHeightPx then
      measurer match
        case Some(textMeasurer) =>
          val placement = TextAlignment.placeLine(
            text = line,
            area = TextAreaPx(
              xPx = cellMetrics.toPixelX(rect.x).toFloat,
              yPx = yPx,
              widthPx = rect.width.toFloat * cellMetrics.charWidth,
              heightPx = lineHeightPx
            ),
            font = font,
            lineHeightPx = lineHeightPx,
            ascentPx = textMetrics.ascent,
            horizontal = TextHorizontalAlignment.Center,
            vertical = TextVerticalAlignment.Top,
            measurer = textMeasurer
          )
          surface.text.drawRunPx(
            placement.xPx,
            placement.yPx,
            placement.widthPx,
            placement.lineHeightPx,
            placement.ascentPx,
            line
          )
        case None =>
          val y       = cellMetrics.toRow(yPx)
          val centerX = rect.x + (rect.width - line.length) / 2
          if centerX >= 0 then CharacterRenderer.renderString(surface, centerX, y, line)

  def renderPage(
    page: StartupPage,
    style: StartPageStyle,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    theme: Theme,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    measurer: Option[TextMeasurer],
    showHints: Boolean = true
  ): Unit =
    style match
      case StartPageStyle.Plain =>
        renderStartPage(page, surface, viewportSize, theme, uiFont, cellMetrics, uiMetrics, measurer, showHints)
      case _ =>
        RendererStartSections(surface, theme, uiFont, cellMetrics, uiMetrics, measurer)
          .render(StartPageLayout.of(page, viewportSize, cellMetrics, uiMetrics, showHints), page, style)

  def renderStartPage(
    page: StartupPage,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    theme: Theme,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    measurer: Option[TextMeasurer],
    showHints: Boolean = true
  ): Unit =
    surface.text.setFont(uiFont)
    val lines         = page.renderLinesWithin(viewportSize.width)
    val lineHeightPx  = math.max(cellMetrics.lineHeight, uiMetrics.lineHeight)
    val totalHeightPx = lines.size * lineHeightPx
    val startYPx      = math.max(0, ((viewportSize.height * cellMetrics.lineHeight) - totalHeightPx) / 2)

    val actionLineToIndex = page.actionLineIndices.zipWithIndex.toMap
    val actionBounds =
      page.actionBounds(viewportSize, cellMetrics, uiMetrics).map(bounds => bounds.index -> bounds).toMap

    lines.zipWithIndex.foreach {
      case (line, lineIndex) =>
        val yPx = startYPx + (lineIndex * lineHeightPx)

        if yPx + lineHeightPx > 0 && yPx < viewportSize.height * cellMetrics.lineHeight then
          val optionIndex = actionLineToIndex.get(lineIndex)
          val isOption    = optionIndex.nonEmpty
          val isSelected  = optionIndex.contains(page.selectedIndex)

          if isSelected then
            surface.setForegroundColor(theme.selection.foreground)
            surface.setBackgroundColor(theme.selection.background)
            surface.enableStyle(theme.focusStyle)
            optionIndex.flatMap(actionBounds.get).foreach { bounds =>
              surface.pixels.fillPixelRect(
                xPx = bounds.xPx,
                yPx = bounds.yPx,
                widthPx = bounds.widthPx,
                heightPx = bounds.heightPx,
                color = theme.selection.background
              )
            }
            renderCenteredStartPageLine(surface, line, yPx, viewportSize, uiFont, cellMetrics, uiMetrics, measurer)
            surface.disableStyle(theme.focusStyle)
          else
            val foreground =
              if lineIndex == 0 || isOption then theme.foreground
              else theme.muted
            surface.setForegroundColor(foreground)
            surface.setBackgroundColor(theme.background)
            renderCenteredStartPageLine(surface, line, yPx, viewportSize, uiFont, cellMetrics, uiMetrics, measurer)
    }

    if showHints then renderBottomHints(page, surface, viewportSize, theme, uiFont, cellMetrics, uiMetrics, measurer)

  /** Keyboard-shortcut hints pinned to the bottom of the screen, outside the vertically-centered menu: the quick-resume
    * line on its own row, with the workflow-preset shortcuts on the row below it.
    */
  private def renderBottomHints(
    page: StartupPage,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    theme: Theme,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    measurer: Option[TextMeasurer]
  ): Unit =
    val lineHeightPx     = math.max(cellMetrics.lineHeight, uiMetrics.lineHeight)
    val viewportHeightPx = viewportSize.height * cellMetrics.lineHeight
    val hintLines =
      page.resume.map(hint => s"[Tab] ${hint.line}").toList ++
        Option
          .when(page.workflows.nonEmpty)(
            page.workflows
              .map(action => action.shortcut.fold(action.label)(key => s"[$key] ${action.label}"))
              .mkString("   ")
          )
          .toList
    hintLines.zipWithIndex.foreach {
      case (line, index) =>
        val rowsFromBottom = hintLines.size - index
        val yPx            = viewportHeightPx - (rowsFromBottom * lineHeightPx)
        if yPx >= 0 && yPx + lineHeightPx <= viewportHeightPx then
          surface.setForegroundColor(theme.muted)
          surface.setBackgroundColor(theme.background)
          renderCenteredStartPageLine(surface, line, yPx, viewportSize, uiFont, cellMetrics, uiMetrics, measurer)
    }

  private def renderCenteredStartPageLine(
    surface: RenderSurface,
    line: String,
    yPx: Int,
    viewportSize: ViewportSize,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    measurer: Option[TextMeasurer]
  ): Unit =
    measurer match
      case Some(textMeasurer) =>
        val lineHeightPx = math.max(cellMetrics.lineHeight, uiMetrics.lineHeight)
        val placement = TextAlignment.placeLine(
          text = line,
          area = TextAreaPx(
            xPx = 0.0f,
            yPx = yPx,
            widthPx = viewportSize.width.toFloat * cellMetrics.charWidth,
            heightPx = lineHeightPx
          ),
          font = uiFont,
          lineHeightPx = lineHeightPx,
          ascentPx = uiMetrics.ascent,
          horizontal = TextHorizontalAlignment.Center,
          vertical = TextVerticalAlignment.Top,
          measurer = textMeasurer
        )
        surface.text.drawRunPx(
          xPx = placement.xPx,
          yPx = placement.yPx,
          bgWidthPx = placement.widthPx,
          lineHeightPx = placement.lineHeightPx,
          ascentPx = placement.ascentPx,
          s = line
        )
      case None =>
        val y = cellMetrics.toRow(yPx)
        val x = math.max(0, (viewportSize.width - line.length) / 2)
        CharacterRenderer.renderString(surface, x, y, line)

  private def centeredBlockTopPx(
    rect: LayoutRect,
    cellMetrics: CellMetrics,
    lineCount: Int,
    lineHeightPx: Int
  ): Int =
    val contentTopPx    = cellMetrics.toPixelY(rect.y)
    val contentHeightPx = rect.height * cellMetrics.lineHeight
    contentTopPx + math.max(0, (contentHeightPx - (lineCount * lineHeightPx)) / 2)
