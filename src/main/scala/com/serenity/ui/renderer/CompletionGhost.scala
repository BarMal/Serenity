package com.serenity.ui.renderer

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme

/** What a query field shows after its caret ([[QueryGhost]]), drawn from where the row's text ends: muted, apart from
  * the label of a match elsewhere, which keeps the row's colour. Kept out of the row's own draw, which stays as small
  * as it was.
  */
private[renderer] object CompletionGhost:

  final private case class Part(text: String, muted: Boolean)

  private val Arrow = " → "

  def renderMeasured(
    surface: RenderSurface,
    x: Int,
    yPx: Int,
    baselinePx: Int,
    caretWidthPx: Int,
    row: OverlayRow,
    theme: Theme,
    foreground: RenderColor,
    font: FontSpec,
    cellMetrics: CellMetrics,
    advances: MeasuredTextAdvances,
    maxRightXPx: Int
  ): Unit =
    // A rest continues the word the caret is in; anything else starts clear of the caret, so the space before it
    // matches the space after the arrow.
    val clearOfCaret = row.ghost.exists {
      case QueryGhost.Rest(_)      => false
      case QueryGhost.Elsewhere(_) => true
    }
    val startPx = cellMetrics.toPixelX(x) + advances.advanceOf(row.plainText, font) +
      (if clearOfCaret then caretWidthPx else 0)
    val shown   = fitted(row.ghost, maxRightXPx - startPx, advances.advanceOf(_, font).toDouble)
    val starts  = shown.scanLeft(startPx.toFloat)((atPx, part) => atPx + advances.advanceOf(part.text, font))
    shown.zip(starts).foreach { (part, atPx) =>
      surface.setForegroundColor(if part.muted then theme.muted else foreground)
      surface.text.drawRunPx(
        atPx,
        yPx,
        advances.advanceOf(part.text, font),
        cellMetrics.lineHeight,
        baselinePx,
        part.text
      )
    }
    if shown.nonEmpty then surface.setForegroundColor(foreground)

  def renderCells(
    surface: RenderSurface,
    x: Int,
    y: Int,
    width: Int,
    row: OverlayRow,
    theme: Theme,
    foreground: RenderColor
  ): Unit =
    val typed  = CellWrapping.cellsOf(row.plainText)
    val shown  = fitted(row.ghost, (width - typed).toDouble, CellWrapping.cellsOf(_).toDouble)
    val starts = shown.scanLeft(x + typed)((at, part) => at + CellWrapping.cellsOf(part.text))
    shown.zip(starts).foreach { (part, at) =>
      surface.setForegroundColor(if part.muted then theme.muted else foreground)
      CharacterRenderer.renderStringPlain(surface, at, y, part.text)
    }
    if shown.nonEmpty then surface.setForegroundColor(foreground)

  private def partsOf(ghost: QueryGhost): List[Part] =
    ghost match
      case QueryGhost.Rest(text)       => List(Part(text, muted = true))
      case QueryGhost.Elsewhere(label) => List(Part(Arrow, muted = true), Part(label, muted = false))

  /** The ghost's parts fitted to `room` as one run, cut with a single ellipsis, empty parts dropped. */
  private def fitted(ghost: Option[QueryGhost], room: Double, measure: String => Double): List[Part] =
    val parts = ghost.fold(List.empty[Part])(partsOf)
    val shown = ghostFitted(parts.map(_.text).mkString, room, measure)
    parts
      .foldLeft((List.empty[Part], shown)) {
        case ((kept, left), part) =>
          val last = kept.size == parts.size - 1
          val take = if last then left else left.take(part.text.length)
          (kept :+ part.copy(text = take), left.drop(take.length))
      }
      ._1
      .filter(_.text.nonEmpty)

  /** `rest` fitted to `room` with an ellipsis, and the label's own trailing dots dropped from a cut one, so it never
    * ends in two.
    */
  private def ghostFitted(rest: String, room: Double, measure: String => Double): String =
    val fitted = ListRowLayout.fit(rest, room, measure)
    if fitted == rest || fitted.isEmpty then fitted
    else
      val kept = fitted.dropRight(ListRowLayout.Ellipsis.length).reverse.dropWhile(c => c == '.' || c == '…').reverse
      if kept.trim.isEmpty then "" else kept + ListRowLayout.Ellipsis
