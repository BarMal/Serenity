package com.serenity.ui.renderer

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme

/** A plain row's inline completion: the untyped rest of a label the query would finish as, drawn muted from where the
  * row's text ends. Kept out of the row's own draw, which stays as small as it was.
  */
private[renderer] object CompletionGhost:

  def renderMeasured(
    surface: RenderSurface,
    x: Int,
    yPx: Int,
    row: OverlayRow,
    theme: Theme,
    foreground: RenderColor,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    maxRightXPx: Int
  ): Unit =
    val startPx = cellMetrics.toPixelX(x) + advances.advanceOf(row.plainText, font)
    val shown   = ghostFitted(row.ghost.getOrElse(""), maxRightXPx - startPx, advances.advanceOf(_, font).toDouble)
    if shown.nonEmpty then
      surface.setForegroundColor(theme.muted)
      surface.text.drawRunPx(
        startPx.toFloat,
        yPx,
        advances.advanceOf(shown, font),
        cellMetrics.lineHeight,
        cellMetrics.ascent,
        shown
      )
      surface.setForegroundColor(foreground)

  def renderCells(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    foreground: RenderColor
  ): Unit =
    val typed = CellWrapping.cellsOf(row.plainText)
    val shown = ghostFitted(row.ghost.getOrElse(""), (width - typed).toDouble, CellWrapping.cellsOf(_).toDouble)
    if shown.nonEmpty then
      surface.setForegroundColor(theme.muted)
      CharacterRenderer.renderStringPlain(surface, x + typed, y, shown)
      surface.setForegroundColor(foreground)

  /** `rest` fitted to `room` with an ellipsis, and the label's own trailing dots dropped from a cut one, so it never
    * ends in two.
    */
  private def ghostFitted(rest: String, room: Double, measure: String => Double): String =
    val fitted = ListRowLayout.fit(rest, room, measure)
    if fitted == rest || fitted.isEmpty then fitted
    else
      val kept = fitted.dropRight(ListRowLayout.Ellipsis.length).reverse.dropWhile(c => c == '.' || c == '…').reverse
      if kept.trim.isEmpty then "" else kept + ListRowLayout.Ellipsis
