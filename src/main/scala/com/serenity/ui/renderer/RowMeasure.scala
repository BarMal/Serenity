package com.serenity.ui.renderer

import com.serenity.config.ListRowShape
import com.serenity.ui.layout.{CellMetrics, OverlayRow, OverlayRowLayout}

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

private[renderer] object RowMeasure:

  /** Two lines are set as a block, their own leading between them, and that block is centred already. A list row's one
    * line is a line of the grid, centred in its row by its painter; any other row is as tall as its box.
    */
  def baselinePx(
    row: OverlayRow,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    heightPx: Option[Int]
  ): Int =
    def centredIn(px: Int): Int = advances.rows.baselinePx(font, px, cellMetrics.ascent)
    row.layout match
      case OverlayRowLayout.List(ListRowShape.TwoLine, _) => cellMetrics.ascent
      case OverlayRowLayout.List(ListRowShape.OneLine, _) => centredIn(cellMetrics.lineHeight)
      case _                                              => centredIn(heightPx.getOrElse(cellMetrics.lineHeight))
