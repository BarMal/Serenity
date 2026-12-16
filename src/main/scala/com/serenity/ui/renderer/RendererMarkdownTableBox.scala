package com.serenity.ui.renderer

import com.serenity.markdown.MarkdownBlockLens.TableRow
import com.serenity.markdown.{MarkdownBlockSpans, MarkdownInlineView, MarkdownTableColumns}
import com.serenity.rope.Rope
import com.serenity.state.models.TextVisualLine
import com.serenity.ui.theme.Theme

/** The box a cell grid draws round a read-mode table: a top border in the room above its header row, a bottom border in
  * the room below its last row (see the layout's `TableBorderLayout`), and its delimiter row as the line between header
  * and body. Every junction sits on a pipe of the table's padded rows, so the box is as wide as the table.
  */
private[renderer] object RendererMarkdownTableBox:

  private val Line = '─'

  /** The top and bottom borders of the table `visualLine` opens or closes, drawn from screen cell `screenX`. */
  def paintBorders(
    surface: RenderSurface,
    view: MarkdownInlineView,
    content: Rope,
    visualLine: TextVisualLine,
    theme: Theme,
    screenX: Int,
    screenRow: Int,
    rightX: Int
  ): Unit =
    view.fences.tableAt(visualLine.bufferLine).filter(_ => view.hidesMarkersOn(visualLine.bufferLine)).foreach {
      table =>
        def border(row: Int, left: Char, junction: Char, right: Char): Unit =
          if row >= 0 && row < surface.viewportHeight then
            pipes(view, content, table)
              .foreach(xs => draw(surface, theme, screenX, row, rightX, xs, left, junction, right))
        if visualLine.spaceBeforePx > 0 && visualLine.bufferLine == table.start && visualLine.startColumn == 0 then
          border(screenRow - 1, '┌', '┬', '┐')
        if visualLine.spaceAfterPx > 0 && visualLine.bufferLine == table.end then border(screenRow + 1, '└', '┴', '┘')
    }

  /** The line between a table's header and its body, in place of the delimiter row `visualLine`, when it is one. */
  def paintDelimiter(
    surface: RenderSurface,
    view: MarkdownInlineView,
    content: Rope,
    visualLine: TextVisualLine,
    theme: Theme,
    screenX: Int,
    screenRow: Int,
    rightX: Int
  ): Boolean =
    view.fences.tableRowAt(visualLine.bufferLine) == TableRow.Delimiter && {
      view.fences.tableAt(visualLine.bufferLine).flatMap(pipes(view, content, _)) match
        case Some(xs) =>
          draw(surface, theme, screenX, screenRow, rightX, xs, '├', '┼', '┤')
          true
        case None => false
    }

  /** The cells of the table's pipes, from its first column: each cell is padded to its column's width, so a pipe falls
    * where the widths before it put it.
    */
  private def pipes(view: MarkdownInlineView, content: Rope, table: Range.Inclusive): Option[Vector[Int]] =
    view.tableColumns
      .of(table)
      .map { columns =>
        val header    = content.getLine(table.start).getOrElse("")
        val cells     = MarkdownTableColumns.cells(header)
        val indent    = header.takeWhile(_.isWhitespace).length
        val leading   = MarkdownBlockSpans.pipeColumns(header).headOption.contains(indent)
        val widths    = cells.indices.map(index => math.round(columns.widthsPx.lift(index).getOrElse(0.0f)))
        val firstLeft = indent + (if leading then 1 else 0)
        val closing = cells
          .zip(widths)
          .foldLeft((firstLeft, Vector.empty[Int])) {
            case ((left, found), (cell, width)) =>
              val right = left + width
              (right + 1, if cell.hasClosingPipe(header) then found :+ right else found)
          }
          ._2
        if leading then indent +: closing else closing
      }
      .filter(_.length >= 2)

  private def draw(
    surface: RenderSurface,
    theme: Theme,
    screenX: Int,
    row: Int,
    rightX: Int,
    pipes: Vector[Int],
    left: Char,
    junction: Char,
    right: Char
  ): Unit =
    for
      first <- pipes.headOption
      last  <- pipes.lastOption
    do
      val text = (first to last).map { x =>
        if x == first then left else if x == last then right else if pipes.contains(x) then junction else Line
      }.mkString
      surface.setForegroundColor(theme.muted)
      surface.setBackgroundColor(theme.background)
      val clipped = text.take(math.max(0, rightX - (screenX + first)))
      if clipped.nonEmpty then surface.putString(screenX + first, row, clipped)
