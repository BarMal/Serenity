package com.serenity.ui.renderer

import com.serenity.state.models.PaneId
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{DirtyLineDiff, PixelRect}

/** Keeps a frame's painting off the pixels it holds correct (#2481). A redrawn row's antialiased ink reaches a little
  * past its band; where the row beside it is kept or copied, that ink would land on pixels that already carry it, and a
  * partly covered edge composited twice is not what a frame drawn from scratch shows.
  */
final class PreservedPixels private (
    context: RenderContext,
    kept: List[PixelRect],
    rowInk: Map[PaneId, PaneRowInk],
    repaintedChrome: List[PixelRect],
    inkModes: Map[PaneId, RowInkMode]
):

  private def clipping: Option[PanelOutlineDrawing] =
    PreservedPixels.clipper(context.surface).filter(_ => kept.nonEmpty)

  def apply(paint: => Unit): Unit = clipping.fold(paint)(_.withoutPixels(kept)(paint))

  /** The rows to paint for `dirtyRows`. Where the surface can clip, a kept row whose ink reaches a redrawn row or
    * chrome the frame paints again is painted too, under the clip, whether or not the frame copies rows: a redrawn band
    * is cleared, so it has lost the ink its kept neighbour put there (a glyph's tail a pixel past its row), and the
    * clip keeps that repaint off the pixels that are kept. Which kept rows reach a redrawn one is
    * [[PaneRowInk.rowsToPaint]]'s, and none on a quiet pane or one painted whole ([[RowInkMode]]); a pane the plan has
    * no rows for has each redrawn row's neighbours painted. A surface that cannot clip paints `dirtyRows`, as those
    * rows would be painted over pixels that are kept.
    */
  def rowsToPaint(dirtyRows: Map[PaneId, Set[Int]]): Map[PaneId, Set[Int]] =
    if clipping.isEmpty then dirtyRows
    else
      dirtyRows.map { (paneId, dirty) =>
        paneId -> (
          if inkModes.get(paneId).exists(_ != RowInkMode.Reaching) then dirty
          else rowInk.get(paneId).fold(DirtyLineDiff.dilate(dirty, Int.MaxValue))(_.rowsToPaint(dirty, repaintedChrome))
        )
      }

  /** Clears `strip`, a strip of a kept band, to `background` and runs `paint` into it alone, kept off every other pixel
    * the frame keeps: what [[SpillRepair]] repaints. A surface that cannot clip paints the rows whole instead, so it
    * has nothing to repair.
    */
  def repairing(strip: PixelRect, background: RenderColor)(paint: => Unit): Unit =
    clipping.foreach { drawing =>
      drawing.withoutPixels(kept.flatMap(PreservedPixels.outside(_, strip))) {
        drawing.withClearedPixels(strip.xPx, strip.yPx, strip.widthPx, strip.heightPx, background)(paint)
      }
    }

object PreservedPixels:

  /** The parts of `rect` outside `hole`: above, below and either side of it. */
  private[renderer] def outside(rect: PixelRect, hole: PixelRect): List[PixelRect] =
    rect.intersection(hole).fold(List(rect)) { cut =>
      List(
        PixelRect(rect.xPx, rect.yPx, rect.widthPx, cut.yPx - rect.yPx),
        PixelRect(rect.xPx, cut.bottomPx, rect.widthPx, rect.bottomPx - cut.bottomPx),
        PixelRect(rect.xPx, cut.yPx, cut.xPx - rect.xPx, cut.heightPx),
        PixelRect(cut.rightPx, cut.yPx, rect.rightPx - cut.rightPx, cut.heightPx)
      ).filter(piece => piece.widthPx > 0 && piece.heightPx > 0)
    }

  private def clipper(surface: RenderSurface): Option[PanelOutlineDrawing] =
    surface.panelOutlines.filter(_.keepsOffPixels).filter(_ => surface.addressesPixels)

  /** Runs `paint` off `kept`, where `surface` can clip. */
  def keepingOff(surface: RenderSurface, kept: List[PixelRect])(paint: => Unit): Unit =
    clipper(surface).filter(_ => kept.nonEmpty).fold(paint)(_.withoutPixels(joinedRows(kept))(paint))

  /** Whether `surface` can keep painting off the pixels a frame holds, so that the planner need not clear the rows
    * beside a redrawn one and repaint them whole.
    */
  def clipsKeptPixels(surface: RenderSurface): Boolean = clipper(surface).isDefined

  /** A frame redrawing only some rows keeps the others; chrome it keeps is left out, as ink beside it is a row's. */
  def of(context: RenderContext, framePlan: Option[FramePlan]): PreservedPixels =
    new PreservedPixels(
      context,
      joinedRows(framePlan.fold(List.empty[PixelRect])(_.keptBands)),
      framePlan.fold(Map.empty[PaneId, PaneRowInk])(_.rowInk),
      framePlan.fold(List.empty[PixelRect])(_.repaintedChrome),
      framePlan.fold(Map.empty[PaneId, RowInkMode])(_.inkModes)
    )

  /** Kept rows are one rect each and mostly adjacent, so a clip of them all is the same few rects, not one per row. */
  private[renderer] def joinedRows(rects: List[PixelRect]): List[PixelRect] =
    PixelRect.joinedColumnRuns(rects.toArray).toList

  /** The kept rects within `margin` of the box a draw is bounded to: where its ink can reach one. */
  private[ui] def near(
    kept: List[PixelRect],
    left: Int,
    top: Int,
    right: Int,
    bottom: Int,
    margin: Int
  ): List[PixelRect] =
    kept.filter(rect =>
      rect.xPx < right + margin && rect.xPx + rect.widthPx > left - margin && rect.yPx < bottom + margin &&
        rect.yPx + rect.heightPx > top - margin
    )
