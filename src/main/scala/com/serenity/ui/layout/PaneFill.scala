package com.serenity.ui.layout

import com.serenity.state.models.{RowStacking, TextVisualLine}

/** How many of the rows laid out from line `topLine` a pane shows, when its own top is `topRow` rows into that line:
  * `rows` of the pane's own font, and past those every row that still ends inside `heightPx`. Rows of small type are
  * shorter than the pane's own, so more of them fit. Without a height every row counts as one of the pane's own.
  */
final private[layout] case class PaneFill(topRow: Int, rows: Int, heightPx: Option[Int], stacking: RowStacking):

  def shown(laidOut: Vector[TextVisualLine]): Vector[TextVisualLine] =
    val fromTop = laidOut.drop(topRow)
    fromTop.take(heightPx.fold(rows)(height => math.max(rows, textBottoms(fromTop).takeWhile(_ <= height).length)))

  /** Whether laying out the next line could show another row. */
  def wantsMore(laidOut: Vector[TextVisualLine]): Boolean =
    laidOut.length < topRow + rows ||
      heightPx.exists(height => textBottoms(laidOut.drop(topRow)).lastOption.forall(_ < height))

  /** The most rows the next line can add to the pane: a row is at least a pixel tall. */
  def roomAfter(laidOut: Vector[TextVisualLine]): Int =
    math.max(0, topRow + heightPx.fold(rows)(math.max(rows, _)) - laidOut.length)

  /** How far below the top row's text each row's text box ends. A pane drops the space above its first row. */
  private def textBottoms(fromTop: Vector[TextVisualLine]): Vector[Int] =
    val dropped  = fromTop.headOption.fold(0)(_.spaceBeforePx)
    val bandTops = fromTop.scanLeft(-dropped)(_ + stacking.bandPx(_))
    bandTops.zip(fromTop).map((bandTop, row) => bandTop + row.spaceBeforePx + stacking.textBoxPx(row))
