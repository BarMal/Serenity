package com.serenity.state.models

/** How a row-mode pane stacks its visual rows, as `TextRowMetrics` paints them: each row's text box -- its measured
  * height and what its paragraph reserves below it, or one grid row on a cell grid -- with the space a heading gives it
  * above and below.
  */
final case class RowStacking(lineHeightPx: Int, measuredLayout: Boolean):

  def textBoxPx(row: TextVisualLine): Int =
    if measuredLayout then (if row.heightPx > 0 then row.heightPx else lineHeightPx) + row.reservedBelowPx
    else lineHeightPx

  /** The pixels `row` takes: the space above it, its text box and the space below it. */
  def bandPx(row: TextVisualLine): Int = row.spaceBeforePx + textBoxPx(row) + row.spaceAfterPx

  /** From the top of `upper`'s text box to the top of `lower`'s, when `lower` is stacked directly beneath it. */
  def textTopStepPx(upper: TextVisualLine, lower: TextVisualLine): Int =
    textBoxPx(upper) + upper.spaceAfterPx + lower.spaceBeforePx

/** A page of a row-mode pane: the pane's height, and how its rows stack into it. */
final case class RowPaging(paneHeightPx: Int, stacking: RowStacking)
