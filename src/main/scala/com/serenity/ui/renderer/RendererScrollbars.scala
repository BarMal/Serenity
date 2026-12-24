package com.serenity.ui.renderer

import com.serenity.state.models.*
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*

/** A pane's scrollbar as it is painted: the strip it lies in, the thumb within it, and the thumb's colour. Two visuals
  * being equal is what lets a screen keep the bar it already shows.
  */
final case class ScrollbarVisual(strip: PixelRect, thumb: PixelRect, color: RenderColor)

/** Each editor pane's scrollbar over the right edge of its text ([[ScrollbarLayout]]).
  *
  * The GUI's bar is an overlay the frame never holds: each thumb goes out with the frame ([[thumbs]]) and the window
  * fills it over the frame as it presents it, beneath the carets. The rows never know it is there, so what a frame
  * builds on is always the text alone, and a bar that moves or changes colour repaints no row and lifts no pixel.
  */
private[renderer] object RendererScrollbars:

  /** The bars of the panes whose strip no overlay or panel covers; a modal covers every one. */
  def visualsFor(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panels: FramePanels
  ): Map[PaneId, ScrollbarVisual] =
    if state.runtime.modalStack.nonEmpty || renderPlan.scrolls.isEmpty || state.runtime.capabilities.isCellGrid then
      Map.empty
    else
      val colors      = state.persisted.theme.scrollbar
      val obstruction = obstructions(context, renderPlan, panels)
      for
        (paneId, extent) <- renderPlan.scrolls
        layout           <- renderPlan.paneLayouts.get(paneId).toList
        strip = ScrollbarLayout.strip(layout.contentRect, context.cellMetrics)
        if !obstruction.exists(_.intersects(strip))
        thumb <- ScrollbarGeometry.thumb(extent, strip.heightPx).toList
        held = state.runtime.pointerGesture.scrollbarGrab.exists(_.paneId == paneId)
      yield paneId -> ScrollbarVisual(
        strip,
        PixelRect(strip.xPx, strip.yPx + thumb.offsetPx, strip.widthPx, thumb.lengthPx),
        if held then colors.thumbHeld else colors.thumb
      )

  /** The panes whose bar differs between `current` and `shown`, which includes one that has just lost its thumb. */
  def changed(current: Map[PaneId, ScrollbarVisual], shown: Map[PaneId, ScrollbarVisual]): Set[PaneId] =
    (current.keySet ++ shown.keySet).filter(paneId => current.get(paneId) != shown.get(paneId))

  /** The strip of each of `paneIds` that has a bar to show. */
  def strips(context: RenderContext, renderPlan: EditorPaneRenderPlan, paneIds: Set[PaneId]): List[PixelRect] =
    paneIds.toList
      .flatMap(renderPlan.paneLayouts.get)
      .map(layout => ScrollbarLayout.strip(layout.contentRect, context.cellMetrics))

  /** The thumbs to fill over the frame. Bars never overlap, so the order only keeps one frame's list like the last's.
    */
  def thumbs(visuals: Map[PaneId, ScrollbarVisual]): List[ThumbPaint] =
    visuals.toList.sortBy(_._1.value).map((_, visual) => ThumbPaint(visual.thumb, visual.color))

  /** Draws each terminal pane's reserved column: the track and thumb in glyphs, or blanks where there is nothing to
    * scroll. The column is the bar's alone, so unlike the GUI's overlay it is simply drawn again whole every frame; the
    * terminal sends only the cells that changed. A modal, overlay or panel over a column leaves it as it is.
    */
  def paintTerminal(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panels: FramePanels
  ): Unit =
    if state.runtime.capabilities.isCellGrid && state.runtime.modalStack.isEmpty then
      val theme       = state.persisted.theme
      val colors      = theme.scrollbar
      val obstruction = obstructions(context, renderPlan, panels)
      renderPlan.paneLayouts.foreach { (paneId, layout) =>
        val column = layout.scrollbarRect
        val pixels = RendererChromePlan.pixelRectOf(context.cellMetrics)(column)
        if column.width > 0 && !obstruction.exists(_.intersects(pixels)) then
          val glyphs = renderPlan.scrolls.get(paneId).flatMap(TerminalScrollbar.glyphs(_, column.height))
          context.surface.setBackgroundColor(theme.background)
          (0 until column.height).foreach { row =>
            val glyph = glyphs.flatMap(_.lift(row))
            context.surface.setForegroundColor(
              if glyph.contains(ScrollGlyph.Track) then colors.track else theme.accent
            )
            context.surface.putString(column.x, column.y + row, glyph.fold(" ")(_.char.toString))
          }
      }

  private def obstructions(
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    panels: FramePanels
  ): List[PixelRect] =
    val contract = renderPlan.layoutContract
    val overlays =
      (contract.aboveCursorOverlayRects ++ contract.belowCursorOverlayRects ++ contract.floatingOverlayRects)
        .map(_._2) ++ contract.expandedSurfaceRects.values
    overlays.map(RendererChromePlan.pixelRectOf(context.cellMetrics)) ++ panels.sites.values.map(_.painted)
