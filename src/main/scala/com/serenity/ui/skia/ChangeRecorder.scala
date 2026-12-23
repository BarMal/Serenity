package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.renderer.DeviceArea

/** What one frame did to the retained surface: the rows it moved, and where it painted. Paint is recorded generously, a
  * pixel wide of what it touches, because a pixel it missed would be left stale in a pooled image that follows the
  * surface by moving rows instead of copying them. Paint recorded before a move is moved by it, which this does not
  * follow, so such a frame reports nothing about its paint.
  */
final private[skia] class ChangeRecorder(
    deviceScaleX: Double,
    deviceScaleY: Double,
    surfaceWidthPx: Int,
    surfaceHeightPx: Int,
    val phases: PresentPhases
):
  import ChangeRecorder.*

  private val recorded = new AtomicReference(Recorded.Empty)

  def moved(area: DeviceArea, dyPx: Int): Unit =
    val move = RasterCopyPlan.Move(area, dyPx)
    val _ = recorded.updateAndGet { frame =>
      val carried = RasterCopyPlan.carried(frame.paint.toList, List(move))
      frame.copy(
        moves = frame.moves :+ move,
        paint = frame.paint ++ carried,
        bands = carried.foldLeft(frame.bands)(_.add(_))
      )
    }

  /** A rect of logical pixels, with `growPx` logical pixels more on every side. */
  def painted(xPx: Double, yPx: Double, widthPx: Double, heightPx: Double, growPx: Double = 0.0): Unit =
    painted(
      DeviceArea.around(
        com.serenity.ui.layout.PixelRect(
          math.floor(xPx - growPx).toInt,
          math.floor(yPx - growPx).toInt,
          math.ceil(widthPx + 2 * growPx).toInt + 1,
          math.ceil(heightPx + 2 * growPx).toInt + 1
        ),
        deviceScaleX,
        deviceScaleY,
        surfaceWidthPx,
        surfaceHeightPx
      )
    )

  /** A cell that continues the area recorded just before it, as a column of cells or a row of them does, extends it
    * instead of being a record of its own, so a frame that paints a thousand cells records a handful of areas. An area
    * one of the [[ChangeRecorder.RecentRecords]] latest records already covers adds no pixel and is not kept: a row's
    * text, squiggles and marks land inside its own record, and every merge a copy plan makes sweeps each record kept.
    */
  def painted(area: DeviceArea): Unit =
    val _ = recorded.updateAndGet { frame =>
      frame.paint.lastOption.flatMap(joinedWith(_, area)) match
        case Some(joined) => frame.copy(paint = frame.paint.dropRight(1) :+ joined, bands = frame.bands.add(area))
        case None =>
          coveringRecent(frame, area) match
            case -1    => frame.copy(paint = frame.paint :+ area, bands = frame.bands.add(area))
            case index => if index == frame.lastCover then frame else frame.copy(lastCover = index)
    }

  def moves: List[RasterCopyPlan.Move] = recorded.get().moves.toList

  /** Merged on request, which is only worth doing for a frame that moved rows. */
  def paint: List[DeviceArea] = RasterCopyPlan.disjoint(paintRecords)

  /** Every area painted, as it was recorded: overlapping, and the caller's to merge with whatever else it has. */
  def paintRecords: List[DeviceArea] = recorded.get().paint.toList

  /** Everything painted as row bands, kept as it is recorded so a frame that paints thousands of areas costs nothing
    * more to plan a copy from.
    */
  def paintBands: List[DeviceArea] = recorded.get().bands.areas

object ChangeRecorder:

  /** How many of the latest records an area is checked against before it is kept. */
  val RecentRecords = 32

  /** The index of a recent record that covers `area`, or -1. The one that covered the last such area is asked first: a
    * row's marks fall one after another inside the same record.
    */
  private def coveringRecent(frame: Recorded, area: DeviceArea): Int =
    val paint  = frame.paint
    val oldest = (paint.length - RecentRecords).max(0)
    @annotation.tailrec
    def from(index: Int): Int =
      if index < oldest then -1 else if covers(paint(index), area) then index else from(index - 1)
    if frame.lastCover >= oldest && covers(paint(frame.lastCover), area) then frame.lastCover
    else from(paint.length - 1)

  private def covers(outer: DeviceArea, inner: DeviceArea): Boolean =
    inner.left >= outer.left && inner.top >= outer.top &&
      inner.left + inner.width <= outer.left + outer.width && inner.top + inner.height <= outer.top + outer.height

  private def joinedWith(last: DeviceArea, next: DeviceArea): Option[DeviceArea] =
    val sameColumn = last.left == next.left && last.width == next.width
    val sameRow    = last.top == next.top && last.height == next.height
    if sameColumn && next.top >= last.top && next.top <= last.top + last.height then
      Some(last.copy(height = (last.top + last.height).max(next.top + next.height) - last.top))
    else if sameRow && next.left >= last.left && next.left <= last.left + last.width then
      Some(last.copy(width = (last.left + last.width).max(next.left + next.width) - last.left))
    else None

  /** `lastCover` is the index of the record that last covered an area recorded after it, or -1. */
  final private case class Recorded(
      moves: Vector[RasterCopyPlan.Move],
      paint: Vector[DeviceArea],
      bands: RowBands,
      lastCover: Int = -1
  )

  private object Recorded:
    val Empty: Recorded = Recorded(Vector.empty, Vector.empty, RowBands.empty)
