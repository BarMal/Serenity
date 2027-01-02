package com.serenity.ui.renderer

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{TextStyle, Theme}

/** A row's input-method pre-edit on a surface that measures text. Split out of [[OverlayRowPainter]], which blanks the
  * pre-edit from the row's glyphs and then has it drawn here, measured.
  */
private[renderer] object OverlayRowPreedit:

  /** `row` with spaces where its pre-edit and the rest of the field are: [[renderPreedit]] draws those, measured, and a
    * row in segments would put wide characters elsewhere, on the cell grid.
    */
  def withoutPreedit(row: OverlayRow): OverlayRow =
    row.preedit.fold(row) { preedit =>
      val drawnLater = preedit.end - preedit.start + preedit.after.length
      def blankedFrom(text: String, from: Int): String =
        text.take(from) + " " * drawnLater.min(text.length - from) + text.drop(from + drawnLater)
      row.copy(
        plainText = blankedFrom(row.plainText, preedit.start.max(0).min(row.plainText.length)),
        segments = preedit.segment.fold(row.segments) { index =>
          row.segments.zipWithIndex.map { (segment, at) =>
            if at == index then
              segment.copy(text = blankedFrom(segment.text, (segment.text.length - drawnLater).max(0)))
            else segment
          }
        }
      )
    }

  /** Draws the pre-edit in its place in the row, as the document shows one ([[CompositionStyling]]): underlined, the
    * clause being converted on the selection background. Its place is found as the caret's is, whatever the row's
    * layout. Only a surface that measures text has an input method composing over it; a terminal does its own.
    */
  def renderPreedit(
    surface: RenderSurface,
    x: Int,
    width: Int,
    yPx: Int,
    row: OverlayRow,
    useMeasuredCursor: Boolean,
    preedit: ShownPreedit,
    theme: Theme,
    foreground: RenderColor,
    background: RenderColor,
    font: FontSpec,
    cellMetrics: CellMetrics,
    baselinePx: Int,
    advances: MeasuredTextAdvances
  ): Unit =
    val rowStyle    = if row.selected then theme.focusStyle else TextStyle.normal
    val rightEdgePx = cellMetrics.toPixelX(x + width).toFloat
    def pxAt(column: Int): Option[Float] =
      OverlayRowCaret
        .placement(row, x, width, column, useMeasuredCursor)
        .map(place => cellMetrics.toPixelX(place.x) + advances.advanceOf(place.textBeforeCursor, font))
    def draw(start: Int, end: Int, style: TextStyle, foreground: RenderColor, background: RenderColor): Unit =
      for
        startPx <- pxAt(start)
        endPx   <- pxAt(end).map(_.min(rightEdgePx))
        if endPx > startPx
      do
        surface.setForegroundColor(foreground)
        surface.setBackgroundColor(background)
        surface.enableStyle(style)
        surface.text.drawRunPx(
          startPx,
          yPx,
          endPx - startPx,
          cellMetrics.lineHeight,
          baselinePx,
          row.plainText.substring(start, end)
        )
        surface.disableStyle(style)
    val from = preedit.start.max(0)
    val to   = preedit.end.min(row.plainText.length)
    val edges = (from :: to :: preedit.clauses.flatMap(clause =>
      List(preedit.start + clause.start, preedit.start + clause.end)
    )).filter(edge => edge >= from && edge <= to).distinct.sorted
    edges.zip(edges.drop(1)).foreach { (start, end) =>
      val converting = preedit.clauses.exists(clause =>
        clause.selected && start >= preedit.start + clause.start && start < preedit.start + clause.end
      )
      draw(
        start,
        end,
        rowStyle.copy(isUnderlined = true),
        if converting then theme.selection.foreground else foreground,
        if converting then theme.selection.background else background
      )
    }
    draw(to, (to + preedit.after.length).min(row.plainText.length), rowStyle, foreground, background)
    surface.setForegroundColor(foreground)
    surface.setBackgroundColor(background)
