package com.serenity.ui.layout

import com.serenity.state.models.TextVisualLine

/** The rows a cell grid draws a read-mode table's top and bottom borders in: a row of room above the header row and
  * below the last row, laid out as heading space is (see [[HeadingSpacingLayout]]), so the wrap and every count of rows
  * stay those of the table without its box.
  */
private[layout] object TableBorderLayout:

  /** `rows` are buffer line `line`'s rows from its first. The room below is left off a line `complete` does not say
    * `rows` end.
    */
  def apply(
    rows: Vector[TextVisualLine],
    line: Int,
    complete: Boolean,
    measuredLayout: Boolean,
    cellMetrics: CellMetrics,
    richText: RichTextContext
  ): Vector[TextVisualLine] =
    val view = richText.markdown
    if measuredLayout || rows.isEmpty || !view.isActive || !view.hidesMarkersOn(line) then rows
    else
      view.fences.tableAt(line).fold(rows) { table =>
        val row = cellMetrics.lineHeight
        val topped =
          if line == table.start then rows.updated(0, rows(0).copy(spaceBeforePx = rows(0).spaceBeforePx + row))
          else rows
        if line == table.end && complete then
          val last = topped.length - 1
          topped.updated(last, topped(last).copy(spaceAfterPx = topped(last).spaceAfterPx + row))
        else topped
      }
