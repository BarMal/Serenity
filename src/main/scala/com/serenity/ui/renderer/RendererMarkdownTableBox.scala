package com.serenity.ui.renderer

import com.serenity.markdown.MarkdownBlockLens.TableRow
import com.serenity.markdown.MarkdownInlineView
import com.serenity.rope.Rope
import com.serenity.state.models.TextVisualLine
import com.serenity.ui.layout.RichTextContext
import com.serenity.ui.theme.Theme

/** The box a cell grid draws round a read-mode table: a top border in the room above its header row, a bottom border in
  * the room below its last row (see the layout's `TableBorderLayout`), and its delimiter row as the line between header
  * and body. Every junction sits on a pipe of the table's padded rows, so the box is as wide as the table.
  */
private[renderer] object RendererMarkdownTableBox:

  private val Line = '─'

  /** The top and bottom borders of the table `visualLine` opens or closes, drawn from screen cell `screenX` on the
    * pane's rows above `bottomRow`.
    */
  def paintBorders(
    surface: RenderSurface,
    view: MarkdownInlineView,
    content: Rope,
    visualLine: TextVisualLine,
    theme: Theme,
    screenX: Int,
    screenRow: Int,
    rightX: Int,
    bottomRow: Int,
    paneCells: Int
  ): Unit =
    view.fences.tableAt(visualLine.bufferLine).filter(_ => view.hidesMarkersOn(visualLine.bufferLine)).foreach {
      table =>
        def border(row: Int, left: Char, junction: Char, right: Char): Unit =
          if row >= 0 && row < math.min(bottomRow, surface.viewportHeight) then
            pipes(view, content, table, paneCells)
              .foreach(xs => draw(surface, theme, screenX, row, rightX, xs, left, junction, right))
        if visualLine.spaceBeforePx > 0 && visualLine.bufferLine == table.start && visualLine.startColumn == 0 then
          border(screenRow - 1, '┌', '┬', '┐')
        if visualLine.spaceAfterPx > 0 && visualLine.bufferLine == table.end then border(screenRow + 1, '└', '┴', '┘')
    }

  /** The table's column lines across a screen row of one of its rows, a row wrapped onto several screen rows keeping
    * its dividers on each. Drawn over the row's cell slices: the space a slice ends on takes no cell, yet sits at the
    * next divider's x.
    */
  def paintDividers(
    surface: RenderSurface,
    view: MarkdownInlineView,
    content: Rope,
    visualLine: TextVisualLine,
    theme: Theme,
    screenX: Int,
    screenRow: Int,
    rightX: Int,
    paneCells: Int
  ): Unit =
    view.fences.tableAt(visualLine.bufferLine).flatMap(pipes(view, content, _, paneCells)).foreach { xs =>
      surface.setForegroundColor(theme.muted)
      surface.setBackgroundColor(theme.background)
      xs.filter(x => screenX + x < rightX).foreach(x => surface.putString(screenX + x, screenRow, "│"))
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
    rightX: Int,
    paneCells: Int
  ): Boolean =
    view.fences.tableRowAt(visualLine.bufferLine) == TableRow.Delimiter && {
      view.fences.tableAt(visualLine.bufferLine).flatMap(pipes(view, content, _, paneCells)) match
        case Some(xs) =>
          draw(surface, theme, screenX, screenRow, rightX, xs, '├', '┼', '┤')
          true
        case None => false
    }

  /** The cells of the table's pipes, from its first column, as its rows are laid out in a pane `paneCells` wide. */
  private def pipes(
    view: MarkdownInlineView,
    content: Rope,
    table: Range.Inclusive,
    paneCells: Int
  ): Option[Vector[Int]] =
    val header = content.getLine(table.start).getOrElse("")
    Some(RichTextContext.cellTablePipeXs(view, table, header, paneCells)).filter(_.length >= 2)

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
