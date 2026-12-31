package com.serenity.ui.renderer

import com.serenity.config.{ListRowShape, StartPageStyle}
import com.serenity.state.models.{StartupAction, StartupPage}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme

/** Paints the start page's sections as [[StartPageLayout]] places them. Lengths are pixels on a surface that measures
  * text and cells on one that does not.
  */
final private[renderer] class RendererStartSections(
    surface: RenderSurface,
    theme: Theme,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    measurer: Option[TextMeasurer]
):

  // Every key cap is as wide as this, whatever its key, so caps in a column line up.
  private val KeyCapRoom   = "  0  "
  private val lineHeightPx = math.max(cellMetrics.lineHeight, uiMetrics.lineHeight)
  private val boldFont     = if theme.focusStyle.isBold then uiFont.copy(bold = true) else uiFont
  private val unitPx       = if measurer.isDefined then 1 else cellMetrics.charWidth
  private val cellUnits    = if measurer.isDefined then cellMetrics.charWidth.toDouble else 1.0

  private def widthOf(font: FontSpec)(text: String): Double =
    measurer.fold(text.length.toDouble)(TextAlignment.measureTextWidth(text, font, _).toDouble)

  def render(layout: StartPageLayout, page: StartupPage, style: StartPageStyle): Unit =
    surface.text.setFont(uiFont)
    val inset  = cellUnits
    val column = RowSpan(layout.columnXPx.toDouble / unitPx + inset, layout.columnWidthPx.toDouble / unitPx - 2 * inset)
    val window = RowSpan(0.0, surface.viewportWidth * cellUnits)
    val centre = style == StartPageStyle.Centred
    layout.bands.foreach { band =>
      band.line match
        case StartPageLine.Title(text) =>
          line(text, theme.foreground, band, column, centred = style != StartPageStyle.Left)
        case StartPageLine.Heading(text) => line(text, theme.muted, band, column, centre)
        case StartPageLine.Status(text)  => line(text, theme.muted, band, column, centre)
        case StartPageLine.Hint(text)    => line(text, theme.muted, band, window, centred = true)
        case StartPageLine.Action(index, action) =>
          val selected = index == page.selectedIndex
          if selected then
            surface.pixels.fillPixelRect(
              layout.columnXPx,
              band.yPx,
              layout.columnWidthPx,
              band.heightPx,
              theme.selection.background
            )
          entry(action, band, column, style, selected)
    }

  final private case class RowSpan(x: Double, width: Double)

  private def line(text: String, colour: RenderColor, band: StartPageBand, span: RowSpan, centred: Boolean): Unit =
    val measure = widthOf(uiFont)
    val shown   = ListRowLayout.fit(text, span.width, measure)
    val x       = if centred then span.x + (span.width - measure(shown)) / 2 else span.x
    draw(shown, x, measure(shown), band, colour, theme.background)

  /** A row's name, what stands beside it and what stands at its right edge. */
  private def partsOf(action: StartupAction, style: StartPageStyle): ListRowParts =
    val folder = action.recent.map(_.folder).filter(_.nonEmpty).map(OverlaySegment(_))
    val key    = action.shortcut.map(key => OverlaySegment(if measurer.isDefined then KeyCapRoom else s"[$key]"))
    val name   = OverlaySegment(action.recent.fold(action.label)(_.name))
    if style == StartPageStyle.Justified then ListRowParts(name, trailing = key.orElse(folder))
    else ListRowParts(name, folder, key)

  private def entry(
    action: StartupAction,
    band: StartPageBand,
    span: RowSpan,
    style: StartPageStyle,
    selected: Boolean
  ): Unit =
    val parts        = partsOf(action, style)
    val measure      = widthOf(uiFont)
    val measureTitle = widthOf(if selected then boldFont else uiFont)
    val natural =
      measureTitle(parts.title.text) + (parts.description.toList ++ parts.trailing)
        .map(part => cellUnits + measure(part.text))
        .sum
    val row =
      if style == StartPageStyle.Centred && natural < span.width then
        RowSpan(span.x + (span.width - natural) / 2, natural)
      else span
    val placed =
      ListRowLayout.place(parts, ListRowShape.OneLine, row.width, cellUnits, measure, Some(measureTitle))
    val (text, quiet, ground) =
      if selected then (theme.selection.foreground, theme.selection.foreground, theme.selection.background)
      else (theme.foreground, theme.muted, theme.background)
    placed.title.foreach { piece =>
      if selected then surface.enableStyle(theme.focusStyle)
      draw(piece.text, row.x + piece.x, measureTitle(piece.text), band, text, ground)
      if selected then surface.disableStyle(theme.focusStyle)
    }
    placed.description.foreach(piece => draw(piece.text, row.x + piece.x, measure(piece.text), band, quiet, ground))
    if action.shortcut.isEmpty then
      placed.trailing.foreach(piece => draw(piece.text, row.x + piece.x, measure(piece.text), band, quiet, ground))
    placed.trailing.zip(action.shortcut).foreach { (piece, key) =>
      val (x, width) = (row.x + piece.x, measure(piece.text))
      if measurer.isEmpty then draw(piece.text, x, width, band, quiet, ground)
      else if piece.text == KeyCapRoom then
        val keyWidth = measure(key.toString)
        draw(key.toString, x + (width - keyWidth) / 2, keyWidth, band, quiet, ground)
        keyCap(x, width, band, if selected then quiet else theme.border)
    }

  /** A one-pixel outline round a key's text; a surface that cannot measure text brackets the key instead. */
  private def keyCap(x: Double, width: Double, band: StartPageBand, colour: RenderColor): Unit =
    val (left, top)  = (math.round(x).toInt, textTop(band) - 1)
    val (wide, tall) = (math.round(width).toInt, lineHeightPx + 2)
    List((left, top, wide, 1), (left, top + tall - 1, wide, 1), (left, top, 1, tall), (left + wide - 1, top, 1, tall))
      .foreach((xPx, yPx, w, h) => surface.pixels.fillPixelRect(xPx, yPx, w, h, colour))

  private def textTop(band: StartPageBand): Int = band.yPx + (band.heightPx - lineHeightPx) / 2

  private def draw(
    text: String,
    x: Double,
    width: Double,
    band: StartPageBand,
    foreground: RenderColor,
    background: RenderColor
  ): Unit =
    val yPx = textTop(band)
    surface.setForegroundColor(foreground)
    surface.setBackgroundColor(background)
    if text.nonEmpty then
      if measurer.isDefined then
        surface.text.drawRunPx(x.toFloat, yPx, width.toFloat, lineHeightPx, uiMetrics.ascent, text)
      else CharacterRenderer.renderString(surface, x.toInt, cellMetrics.toRow(yPx), text)
