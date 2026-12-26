package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import scala.annotation.tailrec

import com.serenity.ui.layout.PixelRect

/** The rows a frame keeps, and where a draw that reaches into some stretch of the surface may paint without touching
  * them.
  *
  * What is left of the surface once the kept rows are cut out is worked out once for the frame, across the whole
  * surface, and each draw takes the part of it within its own reach. The kept rows are few: they are joined before a
  * frame hands them in.
  */
final private[skia] class KeptReach(val rects: List[PixelRect]):
  import KeptReach.*

  private val uncovered = AtomicReference(Option.empty[Uncovered])

  /** The rectangles within `reach` that no kept row covers, as disjoint rectangles, and on the part of the surface that
    * `visible` names: a draw has no pixels to paint outside it. `onSweep` is called when the uncovered part of the
    * surface had to be worked out, which is for the first draw of the frame near kept rows.
    */
  def uncoveredWithin(reach: PixelRect, visible: PixelRect, onSweep: () => Unit): List[PixelRect] =
    val whole = uncovered.get.getOrElse {
      onSweep()
      val found = Uncovered(
        PixelRect.uncoveredWithin(PixelRect(-Unbounded, -Unbounded, 2 * Unbounded, 2 * Unbounded), rects)
      )
      uncovered.set(Some(found))
      found
    }
    PixelRect.clippedTo(visible)(reach).fold(Nil)(bounds => joinedVertically(whole.within(bounds)))

object KeptReach:

  /** Far enough either side of the surface to hold any draw. */
  private val Unbounded = 1 << 29

  /** The uncovered rectangles of a frame by their tops, with the lowest bottom reached by each and those above it, so a
    * draw finds the first that can reach down into it without looking at those above.
    */
  final private class Uncovered(found: List[PixelRect]):
    private val byTop   = found.sortBy(_.yPx).toVector
    private val reached = byTop.scanLeft(Int.MinValue)((lowest, rect) => lowest.max(rect.bottomPx)).drop(1)

    /** `bounds`' part of every rectangle that reaches into it. */
    def within(bounds: PixelRect): List[PixelRect] =
      Iterator
        .range(firstReaching(bounds.yPx, 0, byTop.length), byTop.length)
        .map(byTop)
        .takeWhile(_.yPx < bounds.bottomPx)
        .flatMap(PixelRect.clippedTo(bounds))
        .toList

    /** The first index in `from` until `until` whose rectangle, or one above it, reaches below `top`. */
    @tailrec private def firstReaching(top: Int, from: Int, until: Int): Int =
      if from >= until then from
      else
        val middle = (from + until) >>> 1
        if reached(middle) > top then firstReaching(top, from, middle) else firstReaching(top, middle + 1, until)

  /** `pieces`, disjoint, with those of the same x and width that abut vertically merged into one. */
  private def joinedVertically(pieces: List[PixelRect]): List[PixelRect] =
    pieces match
      case Nil | _ :: Nil => pieces
      case _ =>
        pieces.sortBy(piece => (piece.xPx, piece.widthPx, piece.yPx)).foldLeft(List.empty[PixelRect]) {
          case (above :: earlier, piece)
              if above.xPx == piece.xPx && above.widthPx == piece.widthPx && above.bottomPx == piece.yPx =>
            above.copy(heightPx = above.heightPx + piece.heightPx) :: earlier
          case (joined, piece) => piece :: joined
        }
