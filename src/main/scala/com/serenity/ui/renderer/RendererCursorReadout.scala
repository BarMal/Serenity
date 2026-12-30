package com.serenity.ui.renderer

import com.serenity.state.models.*
import com.serenity.ui.layout.*

/** Paints the cursor readout (#3225) where [[ReadoutPlacement]] puts it: muted, with no fill of its own, after the
  * pane's content like a chapter ghost. A terminal draws it on the cell grid, dim, as it draws a ghost.
  */
object RendererCursorReadout:

  /** Where the active pane paints the shown readout, if it paints one. */
  def placement(
    state: AppState,
    context: RenderContext,
    paneId: PaneId,
    rect: LayoutRect,
    snapshot: TextLayoutSnapshot
  ): Option[ReadoutPlacement.Placed] =
    for
      readout <- CursorReadout.shown(state)
      if state.persisted.layout.activeEditorPaneId.contains(paneId)
      buffer <- state.persisted.buffers.get(readout.anchor.bufferId)
      if state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId).contains(buffer.id)
      placed <- ReadoutPlacement.of(
        visibleRows(rect, snapshot, context),
        readout.anchor.cursor.line,
        (context.cellMetrics.toPixelX(rect.right) - context.cellMetrics.toPixelX(rect.x)).toFloat,
        context.cellMetrics.charWidth.toFloat,
        readout.text,
        measure(context, buffer)
      )
    yield placed

  /** Paints the readout on the active pane, if its row is among `dirtyRowsByPane`'s for it (or the pane is not named).
    */
  def render(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    dirtyRowsByPane: Map[PaneId, Set[Int]]
  ): Unit =
    for
      paneId     <- state.persisted.layout.activeEditorPaneId
      paneLayout <- renderPlan.paneLayouts.get(paneId)
      snapshot   <- renderPlan.snapshots.get(paneId)
      if renderPlan.columnSnapshotsFor(paneId).isEmpty
      placed <- placement(state, context, paneId, paneLayout.contentRect, snapshot)
      if dirtyRowsByPane.get(paneId).forall(_.contains(placed.row))
      visualLine <- snapshot.visualLines.lift(placed.row)
      buffer <- state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId).flatMap(state.persisted.buffers.get)
    do paint(placed, visualLine, paneLayout.contentRect, snapshot, buffer, state.persisted.theme, context)

  private def visibleRows(
    rect: LayoutRect,
    snapshot: TextLayoutSnapshot,
    context: RenderContext
  ): Vector[ReadoutPlacement.Row] =
    val measured = RendererPaneSetup.usesMeasuredDrawing(snapshot, context)
    snapshot.visualLines.zipWithIndex
      .takeWhile((_, index) =>
        RendererPaneContent.visualLineFits(rect, index, context, snapshot) &&
          RendererPaneContent.visualLineVisible(rect, index, context, snapshot)
      )
      .map { (visualLine, _) =>
        val endPx =
          if measured then visualLine.xOffsetPx + visualLine.widthPx
          else
            context.cellMetrics
              .toPixelX(RendererPaneContent.visualLineCellOffset(visualLine, context) + visualLine.text.length)
              .toFloat
        ReadoutPlacement.Row(visualLine.bufferLine, endPx)
      }

  private def measure(context: RenderContext, buffer: Buffer): String => Float =
    context.textMeasurer match
      case Some(measurer) =>
        val font = context.fontForBuffer(buffer)
        text => measurer.glyphWidthPx(font, text)
      case None => text => (text.length * context.cellMetrics.charWidth).toFloat

  private def paint(
    placed: ReadoutPlacement.Placed,
    visualLine: TextVisualLine,
    rect: LayoutRect,
    snapshot: TextLayoutSnapshot,
    buffer: Buffer,
    theme: com.serenity.ui.theme.Theme,
    context: RenderContext
  ): Unit =
    val surface = context.surface
    surface.text.setFont(context.fontForBuffer(buffer))
    surface.setForegroundColor(theme.placeholder)
    surface.setBackgroundColor(theme.background)
    if RendererPaneSetup.usesMeasuredDrawing(snapshot, context) then
      val xPx = context.cellMetrics.toPixelX(rect.x).toFloat + placed.xPx
      surface.text.drawRunPx(
        xPx,
        RendererPaneContent.visualLineTopPx(rect, placed.row, context, snapshot),
        context.cellMetrics.toPixelX(rect.right).toFloat - xPx,
        RendererPaneContent.rowHeightPxFor(visualLine, snapshot),
        RendererPaneContent.rowAscentPxFor(visualLine, snapshot),
        placed.text
      )
    else
      CharacterRenderer.renderString(
        surface,
        rect.x + context.cellMetrics.toCol(placed.xPx.round),
        RendererPaneContent.textRowMetrics(rect, context, snapshot).screenRow(placed.row),
        placed.text
      )
    surface.setForegroundColor(theme.foreground)
