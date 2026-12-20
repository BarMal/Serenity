package com.serenity.ui.renderer

import com.serenity.state.models.TextVisualLine
import com.serenity.ui.theme.{StyledText, TextStyle, Theme}

/** Paints a row placed by its stops (a read-mode table row wrapped within its columns on a cell grid): each column the
  * row holds is drawn at its own stop's x, in the style its piece of the line has, and a pipe as a box line. A column
  * that takes no cell, a hidden marker or a space at a wrap, is not drawn.
  */
private[renderer] object StopPlacedRowRenderer:

  def paint(
    surface: RenderSurface,
    screenX: Int,
    screenY: Int,
    visualLine: TextVisualLine,
    segments: Option[List[StyledText]],
    theme: Theme,
    rightX: Int
  ): Unit =
    val row    = visualLine.row
    val styles = styleByOffset(visualLine.text, segments, theme)
    (0 until row.caretCount).foreach { stop =>
      val offset = row.caretOffsets(stop)
      val x      = row.caretXs(stop)
      val takes  = stop + 1 >= row.caretCount || row.caretXs(stop + 1) > x
      if offset < visualLine.text.length && takes then
        val cellX = screenX + x.toInt
        if cellX < rightX && cellX >= 0 then
          val piece = styles(offset)
          val glyph = visualLine.text.charAt(offset)
          surface.setForegroundColor(if glyph == '|' then theme.muted else piece.foregroundColor)
          surface.setBackgroundColor(piece.backgroundColor)
          surface.enableStyle(piece.style)
          surface.putString(cellX, screenY, if glyph == '|' then "│" else glyph.toString)
          surface.disableStyle(piece.style)
    }

  /** The piece of `segments` each character of `text` is in, or the theme's plain text where there are none. */
  private def styleByOffset(text: String, segments: Option[List[StyledText]], theme: Theme): IndexedSeq[StyledText] =
    val plain = StyledText("", TextStyle.normal, theme.foreground, theme.background)
    val laid  = segments.getOrElse(Nil).flatMap(piece => Vector.fill(piece.content.length)(piece)).toIndexedSeq
    IndexedSeq.tabulate(text.length)(offset => laid.lift(offset).getOrElse(plain))
