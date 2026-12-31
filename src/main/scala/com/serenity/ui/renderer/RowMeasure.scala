package com.serenity.ui.renderer

import com.serenity.ui.layout.CellMetrics

/** What a row on a surface that measures its text needs to place part of it by pixels.
  *
  * @param font
  *   the font the row's text is drawn in, its focus style included.
  * @param insetPx
  *   how far right of its cells the row's text is shifted.
  */
final private[renderer] case class RowMeasure(
    advances: MeasuredTextAdvances,
    font: FontSpec,
    cells: CellMetrics,
    topPx: Int,
    baselinePx: Int,
    insetPx: Double
)
