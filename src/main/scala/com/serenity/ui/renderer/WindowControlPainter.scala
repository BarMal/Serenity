package com.serenity.ui.renderer

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*

/** Paints a drawn title bar's controls: the one under the pointer (marked selected) gets its colour behind it, and
  * every icon is stroked in one batch a control. Only a surface of pixels has a title bar to draw; a grid of cells has
  * none.
  */
object WindowControlPainter:

  def paint(
    surface: RenderSurface,
    composition: ResolvedSurfaceComposition,
    palette: WindowControlPalette[RenderColor],
    cells: CellMetrics
  ): Unit =
    if surface.addressesPixels then
      composition.paintBoxes.foreach { box =>
        box.focusId.flatMap(TitleBarSurfaceComposition.controlKindOf).foreach { kind =>
          val x          = math.round(box.rect.x * cells.charWidth).toInt
          val y          = math.round(box.rect.y * cells.lineHeight).toInt
          val width      = math.round(box.rect.width * cells.charWidth).toInt
          val height     = math.round(box.rect.height * cells.lineHeight).toInt
          val state      = WindowControlState(hovered = box.selected)
          val background = WindowControlPaint.background(kind, palette, state)
          if background != palette.titleBackground then surface.pixels.fillPixelRect(x, y, width, height, background)
          val icon = WindowControlIcon.strokes(kind, width, height)
          surface.pixels.strokeLines(
            IArray.tabulate(icon.length)(index => icon(index) + (if index % 2 == 0 then x else y)),
            WindowControlIcon.strokeWidth(height),
            WindowControlPaint.foreground(kind, palette, state)
          )
        }
      }
