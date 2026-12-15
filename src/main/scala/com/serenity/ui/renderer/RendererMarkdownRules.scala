package com.serenity.ui.renderer

import com.serenity.markdown.MarkdownInlineView
import com.serenity.state.models.TextVisualLine
import com.serenity.ui.theme.Theme

/** The horizontal line a live preview draws in place of a thematic break or a table's delimiter row, whose characters
  * are hidden and take no width: a 1 px line on a pixel surface, a row of box-drawing cells on a cell grid.
  */
private[renderer] object RendererMarkdownRules:

  def paint(
    surface: RenderSurface,
    view: MarkdownInlineView,
    visualLine: TextVisualLine,
    theme: Theme,
    leftPx: Float,
    rightPx: Float,
    lineTopPx: Int,
    lineHeightPx: Int,
    onCells: Boolean
  ): Unit =
    if view.isActive && visualLine.startColumn == 0 && view.drawsRuleOn(visualLine.bufferLine, visualLine.text) then
      val widthPx = (rightPx - leftPx).toInt
      if onCells then
        surface.setForegroundColor(theme.muted)
        surface.setBackgroundColor(theme.background)
        surface.putString(leftPx.toInt, lineTopPx, CellGlyph * widthPx)
      else surface.pixels.fillPixelRect(leftPx.toInt, lineTopPx + lineHeightPx / 2, widthPx, 1, theme.muted)

  private val CellGlyph = "─"
