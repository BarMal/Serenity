package com.serenity.ui.renderer

import com.serenity.config.AppConfig
import com.serenity.state.models.*
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme

/** The package's caret authority: it paints the caret glyph(s) for a buffer's cursors, and owns the pane-clipping
  * geometry every caret and measured run in the package is placed by. [[measuredRunWidthWithin]] is public because
  * [[RendererHighlights]] clips selection and diagnostic backgrounds to the same right edge a caret is clipped to, and
  * a highlight that clipped differently would bleed past the pane the caret stops at.
  */
object RendererCursorGlyphs:

  /** Paint every visible cursor in `buffer` and report the pixel rect each one occupies, so a caller can bound a
    * repaint to cover them.
    */
  def renderCursors(
    buffer: Buffer,
    rect: LayoutRect,
    theme: Theme,
    config: AppConfig,
    context: RenderContext,
    snapshot: TextLayoutSnapshot,
    currentFindMatch: Option[FindHighlight],
    paintsCursor: CursorPosition => Boolean = _ => true
  ): List[PixelRect] =

    buffer.editing.cursors.toList.zipWithIndex.filter((cursor, _) => paintsCursor(cursor.position)).flatMap {
      (cursor, cursorIndex) =>
        val isPrimaryCursor = cursorIndex == 0
        val shouldRenderCursor =
          context.cursorVisible || (buffer.editing.cursors.size > 1 && !isPrimaryCursor)
        val rowMetrics = RendererPaneContent.textRowMetrics(rect, context, snapshot)
        TextGeometry.caretPlacement(cursor.position, rect, context.cellMetrics, snapshot, rowMetrics) match
          case Some((visualLine, caret)) if shouldRenderCursor =>
            if RendererPaneContent.visualLineVisible(rect, visualLine, context, snapshot)
            then
              context.surface.pixels.fillCaret(
                caret.xPx,
                caret.yPx,
                caret.widthPx,
                caret.heightPx,
                if currentFindMatch.exists(_.covers(cursor.position)) then RendererHighlights.onCurrentFindMatch(theme)
                else cursorColorFor(config, theme, context, isPrimaryCursor),
                caretStyleAt(buffer, cursor.position, snapshot)
              )
              List(caret)
            else Nil
          case _ => Nil
    }

  /** The formatting the caret at `position` shows: Markdown emphasis and strikethrough on a Markdown buffer, the rich
    * text style at the caret on a prose buffer, and none anywhere else.
    */
  private def caretStyleAt(buffer: Buffer, position: CursorPosition, snapshot: TextLayoutSnapshot): CaretStyle =
    val view = snapshot.markdownInline
    if view.isActive then
      val line = buffer.document.content.getLine(position.line).getOrElse("")
      CaretStyle.forMarkdownRuns(view.runsOn(position.line, line), position.column)
    else CaretStyle.forRichText(buffer, position)

  def measuredRunWidthWithin(
    rect: LayoutRect,
    context: RenderContext,
    startXPx: Float,
    endXPx: Float
  ): Option[Float] =
    val rightXPx = context.cellMetrics.toPixelX(rect.right).toFloat
    Option.when(startXPx < rightXPx)(math.max(0.0f, math.min(endXPx, rightXPx) - startXPx)).filter(_ > 0.0f)

  def cursorColorFor(
    config: AppConfig,
    theme: Theme,
    context: RenderContext,
    isPrimaryCursor: Boolean
  ): RenderColor =
    val activeColor =
      context.cursorColorOverride.getOrElse(config.cursorColors.activeOr(theme.cursor))
    if isPrimaryCursor then activeColor
    else config.cursorColors.inactiveOr(activeColor)
