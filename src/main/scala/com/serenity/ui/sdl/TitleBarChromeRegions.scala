package com.serenity.ui.sdl

import com.serenity.state.models.AppState
import com.serenity.ui.layout.{
  CellMetrics,
  ChromeFrame,
  LogicalPixelRect,
  PixelRect,
  TitleBarRow,
  TitleBarSurfaceComposition,
  ViewportSize
}

/** Where a window drawing its own title bar moves and resizes from, worked out from the frame it paints: the row it is
  * drawn in moves the window, except where a menu title or a control sits, and the window resizes from its edges unless
  * it is maximized or full screen.
  */
object TitleBarChromeRegions:

  /** How far in from each edge, in logical pixels, a press resizes the window. */
  val ResizeEdgeLogicalPx = 6

  def of(
    state: AppState,
    cells: CellMetrics,
    viewport: ViewportSize,
    logicalWidth: Int,
    logicalHeight: Int,
    units: WindowUnits,
    fullScreen: Boolean,
    moves: ChromeRegions.MoveBy = ChromeRegions.MoveBy.Sdl
  ): ChromeRegions =
    val titleBar = state.runtime.titleBar
    if !titleBar.drawn then ChromeRegions.None
    else
      val row = ChromeFrame.of(state, viewport).menuBarRect
      val carved = row.toList.flatMap(rect =>
        TitleBarSurfaceComposition
          .forRow(TitleBarRow.of(state, Nil), rect)
          .hitRegions
          .map(hit => pixels(hit.rect, cells))
      )
      ChromeRegions(
        width = units.toWindow(logicalWidth),
        height = units.toWindow(logicalHeight),
        draggable = IArray.from(
          row.map(rect => units.toWindow(pixels(LogicalPixelRect(rect.x, rect.y, rect.width, rect.height), cells)))
        ),
        controls = IArray.from(carved.map(units.toWindow)),
        resizeEdge = if titleBar.maximized || fullScreen then 0 else units.toWindow(ResizeEdgeLogicalPx),
        moves = moves
      )

  // Rounded as the title bar is painted, so a press lands on what it shows.
  private def pixels(rect: LogicalPixelRect, cells: CellMetrics): PixelRect =
    val left   = math.round(rect.x * cells.charWidth).toInt
    val top    = math.round(rect.y * cells.lineHeight).toInt
    val right  = math.round((rect.x + rect.width) * cells.charWidth).toInt
    val bottom = math.round((rect.y + rect.height) * cells.lineHeight).toInt
    PixelRect(left, top, right - left, bottom - top)
