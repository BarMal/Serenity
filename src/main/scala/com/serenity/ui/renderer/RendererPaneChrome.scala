package com.serenity.ui.renderer

import com.serenity.config.PaneHeaderStyle
import com.serenity.state.models.*
import com.serenity.ui.color.RenderColor
import com.serenity.ui.fonts.FontDerivation
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{TextStyle, Theme}

/** Paints the chrome that belongs to one editor pane rather than to the document rows inside it: its header and its top
  * and bottom spacers. Both are pure functions of state a frame can tell has not changed, so [[RendererFramePlanner]]
  * repaints them only when [[ChromeRepaint]] says so.
  */
private[renderer] object RendererPaneChrome:

  /** A header's colours, and whether bold and a line mark it as the active pane's. */
  final private case class Look(foreground: RenderColor, fill: RenderColor, marked: Boolean)

  private def lookOf(theme: Theme, style: PaneHeaderStyle, isActive: Boolean): Look =
    (style, isActive) match
      case (PaneHeaderStyle.Quiet, true)  => Look(theme.foreground, theme.background, marked = true)
      case (PaneHeaderStyle.Quiet, false) => Look(theme.muted, theme.background, marked = false)
      case (PaneHeaderStyle.Filled, true) =>
        Look(theme.selection.foreground, theme.selection.background, marked = false)
      case (PaneHeaderStyle.Filled, false) => Look(theme.panel.foreground, theme.panel.background, marked = false)

  def renderHeader(
    pane: EditorPane,
    buffer: Option[Buffer],
    paneLayout: EditorPaneLayout,
    state: AppState,
    context: RenderContext,
    contract: EditorLayoutContract
  ): Unit =
    val surface    = context.surface
    val theme      = state.persisted.theme
    val headerRect = contract.paneHeaderRect(pane.id).getOrElse(paneLayout.headerRect)
    if headerRect.height > 0 then
      surface.text.setFont(context.uiFont)
      val titleRect = contract.paneTitleRect(pane.id).getOrElse(paneLayout.titleRect)
      val look = lookOf(
        theme,
        state.persisted.config.interfaceConfig.paneHeaderStyle,
        state.persisted.layout.activeEditorPaneId.contains(pane.id)
      )
      surface.setBackgroundColor(look.fill)
      surface.setForegroundColor(look.foreground)
      fillHeader(headerRect, look.fill, state, context, contract)

      val title     = titleOf(buffer, state.persisted.config.interfaceConfig.fileNamePlaces.paneHeader)
      val maxWidth  = math.max(1, titleRect.width - 2)
      val shown     = if title.length > maxWidth then title.take(maxWidth - 3) + "..." else title
      val markStyle = if surface.addressesPixels then TextStyle.bold else TextStyle.bold.combine(TextStyle.underlined)
      if look.marked then surface.enableStyle(markStyle)
      val titleSpanPx = drawTitle(
        shown,
        titleRect,
        if look.marked then FontDerivation.styled(context.uiFont, markStyle) else context.uiFont,
        context
      )
      if look.marked then
        surface.disableStyle(markStyle)
        titleSpanPx.filter(_ => surface.addressesPixels).foreach(markActive(_, headerRect, theme, state, context))

  private def titleOf(buffer: Option[Buffer], named: Boolean): String =
    buffer.fold("No Buffer") { shown =>
      val name = Option.when(named)(shown.document.filePath.fold(s"Buffer ${shown.id.value}")(_.getFileName.toString))
      (name.toList ++ Option.when(shown.document.isDirty)("unsaved")).mkString(" - ")
    }

  private def fillHeader(
    headerRect: LayoutRect,
    fill: RenderColor,
    state: AppState,
    context: RenderContext,
    contract: EditorLayoutContract
  ): Unit =
    val surface = context.surface
    val config  = state.persisted.config
    val corners = CornerRounding.corners(
      ChromeElement.PaneHeader,
      headerRect,
      context.windowSize(state),
      config.dockedCornerStyle,
      config.paneHeaderCorners
    )
    val rounded = surface.panelOutlines.exists(
      _.fillRoundRect(
        headerRect.x,
        headerRect.y,
        headerRect.width,
        headerRect.height,
        corners,
        config.scaledUiCornerRadiusPx,
        fill,
        CornerUnderlay.over(headerRect, corners, contract, state.persisted.theme)
      )
    )
    if !rounded then surface.putString(headerRect.x, headerRect.y, " " * headerRect.width)

  /** Draws the title centred, and says where: its left edge and width in pixels, when the surface measures text. */
  private def drawTitle(
    title: String,
    titleRect: LayoutRect,
    font: FontSpec,
    context: RenderContext
  ): Option[(Float, Float)] =
    context.textMeasurer match
      case Some(measurer) =>
        val placed = TextAlignment.placeLine(
          title,
          TextAreaPx(
            xPx = context.cellMetrics.toPixelX(titleRect.x).toFloat,
            yPx = context.cellMetrics.toPixelY(titleRect.y),
            widthPx = titleRect.width * context.cellMetrics.charWidth.toFloat,
            heightPx = context.cellMetrics.lineHeight
          ),
          font,
          context.cellMetrics.lineHeight,
          context.cellMetrics.ascent,
          TextHorizontalAlignment.Center,
          TextVerticalAlignment.Top,
          measurer
        )
        if title.nonEmpty then
          context.surface.text
            .drawRunPx(placed.xPx, placed.yPx, placed.widthPx, placed.lineHeightPx, placed.ascentPx, title)
        Some((placed.xPx, placed.widthPx))
      case None =>
        val centerX = titleRect.x + math.max(0, (titleRect.width - title.length) / 2)
        CharacterRenderer.renderString(context.surface, centerX, titleRect.y, title)
        None

  private def markActive(
    titleSpanPx: (Float, Float),
    headerRect: LayoutRect,
    theme: Theme,
    state: AppState,
    context: RenderContext
  ): Unit =
    // A header with nothing to say is still marked, along its whole width.
    val (leftPx, widthPx) =
      if titleSpanPx._2 > 0.0f then titleSpanPx
      else
        val metrics = context.cellMetrics
        (metrics.toPixelX(headerRect.x).toFloat, (headerRect.width * metrics.charWidth).toFloat)
    val thickness = math.round(state.persisted.config.scaledUiOutlineThicknessPx).max(1)
    context.surface.pixels.fillPixelRect(
      math.floor(leftPx.toDouble).toInt,
      context.cellMetrics.toPixelY(headerRect.bottom) - thickness,
      math.ceil(widthPx.toDouble).toInt,
      thickness,
      theme.activePane
    )

  def renderVerticalSpacers(paneLayout: EditorPaneLayout, state: AppState, context: RenderContext): Unit =
    context.surface.setBackgroundColor(state.persisted.theme.margin)
    List(paneLayout.topSpacerRect, paneLayout.bottomSpacerRect)
      .filter(rect => rect.width > 0 && rect.height > 0)
      .foreach(rect => context.surface.fillRect(rect.x, rect.y, rect.width, rect.height, ' '))
