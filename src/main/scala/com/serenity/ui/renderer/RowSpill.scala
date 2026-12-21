package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import com.serenity.state.models.{PaneId, TextVisualLine}
import com.serenity.ui.layout.PixelRect

/** How far up and down the ink of some painting reaches, in logical pixels of the frame. */
enum VerticalInk:
  case Blank
  case Spanning(topPx: Double, bottomPx: Double)

  /** Painted by something whose ink the surface cannot place, so it may reach anywhere. */
  case Unknown

  def including(topPx: Double, bottomPx: Double): VerticalInk = this match
    case Blank                 => Spanning(topPx, bottomPx)
    case Spanning(top, bottom) => Spanning(top.min(topPx), bottom.max(bottomPx))
    case Unknown               => Unknown

  def ++(other: VerticalInk): VerticalInk = other match
    case Blank                 => this
    case Spanning(top, bottom) => including(top, bottom)
    case Unknown               => Unknown

/** How far past the top and the bottom of its band a painted row's ink reaches, in logical pixels: the ink a frame that
  * clears the band beside it has to put back (#2662).
  */
final case class RowSpill(abovePx: Double, belowPx: Double)

object RowSpill:

  val Inside: RowSpill = RowSpill(0.0, 0.0)

  /** The spill of `ink` painted by the row whose band runs from `bandTopPx` to `bandBottomPx`, rounded out to whole
    * device pixels at `deviceScale`. A device pixel a band edge cuts through belongs to both bands, so ink that reaches
    * into it is past the edge. `None` when the ink is unknown.
    */
  def of(ink: VerticalInk, bandTopPx: Int, bandBottomPx: Int, deviceScale: Double): Option[RowSpill] =
    ink match
      case VerticalInk.Blank   => Some(Inside)
      case VerticalInk.Unknown => None
      case VerticalInk.Spanning(topPx, bottomPx) =>
        val scale       = deviceScale.max(Double.MinPositiveValue)
        val aboveDevice = math.ceil(bandTopPx * scale) - math.floor(topPx * scale)
        val belowDevice = math.ceil(bottomPx * scale) - math.floor(bandBottomPx * scale)
        Some(RowSpill(aboveDevice.max(0.0) / scale, belowDevice.max(0.0) / scale))

/** Which row a recorded spill belongs to: the buffer line and the column it starts at, as
  * [[com.serenity.ui.layout.RowMoves]] finds a row again in a later frame.
  */
final case class RowKey(bufferLine: Int, startColumn: Int)

object RowKey:
  def of(line: TextVisualLine): RowKey = RowKey(line.bufferLine, line.startColumn)

/** A pane's row bands this frame and the spill recorded for each row when its pixels were painted (`None` where none
  * was), with no recorded spill reaching further than `reachPx`.
  */
final case class PaneRowInk(bands: Vector[PixelRect], spillOf: Int => Option[RowSpill], reachPx: Double):

  /** `dirty`, and the kept rows whose ink reaches the band of one of them: those have ink in a band the frame clears. A
    * kept row with no recorded spill might reach either neighbour, so it is painted beside any dirty row. Only rows
    * within `reachPx` of a dirty one are looked at.
    */
  def rowsToPaint(dirty: Set[Int]): Set[Int] =
    if dirty.isEmpty || dirty.size >= bands.length then dirty
    else
      val redrawn = dirty.toList.flatMap(row => bands.lift(row))
      def reachesRedrawn(fromPx: Double, untilPx: Double): Boolean =
        untilPx > fromPx && redrawn.exists(band => band.yPx < untilPx && band.bottomPx > fromPx)
      def reaches(row: Int): Boolean =
        spillOf(row) match
          case Some(spill) =>
            val band = bands(row)
            reachesRedrawn(band.bottomPx, band.bottomPx + spill.belowPx) ||
            reachesRedrawn(band.yPx - spill.abovePx, band.yPx)
          case None => dirty.contains(row - 1) || dirty.contains(row + 1)
      dirty ++ dirty.flatMap(near).diff(dirty).filter(reaches)

  /** The rows beside `row` and those further away whose band is within [[reachPx]] of it. */
  private def near(row: Int): Iterable[Int] =
    bands.lift(row).fold(Iterable.empty[Int]) { band =>
      val above =
        (row - 1 to 0 by -1).takeWhile(other => other == row - 1 || bands(other).bottomPx + reachPx > band.yPx)
      val below =
        (row + 1 until bands.length).takeWhile(other => other == row + 1 || bands(other).yPx - reachPx < band.bottomPx)
      above ++ below
    }

/** What a pane's rows spilled when they were last painted, by row, and as far as any of them reaches. */
final case class PaneSpills(byRow: Map[RowKey, RowSpill], reachPx: Double):
  def spillOf(key: RowKey): Option[RowSpill] = byRow.get(key)

object PaneSpills:
  val Empty: PaneSpills = PaneSpills(Map.empty, 0.0)

  private[renderer] def reachOf(spills: Iterable[RowSpill]): Double =
    spills.foldLeft(0.0)((reach, spill) => reach.max(spill.abovePx).max(spill.belowPx))

/** The spills a surface's rows were last painted with, carried from frame to frame: a kept row's pixels are those of
  * its last paint, so its spill is that paint's.
  */
object RowSpillMemory:

  /** Rows a pane may have remembered, beyond those it shows, before the ones it no longer shows are dropped. */
  private val Slack = 64

  /** The spills after a frame: what `painted` measured, where it could, and otherwise what was remembered. A row
    * painted with ink that could not be placed is forgotten. Rows that are not `current` are dropped once there are
    * more than a few of them, so a frame that paints nothing new costs nothing.
    */
  def next(
    previous: PaneSpills,
    current: => Iterable[RowKey],
    currentCount: Int,
    painted: Map[RowKey, Option[RowSpill]]
  ): PaneSpills =
    if painted.isEmpty then previous
    else if painted.size >= currentCount then
      val byRow = painted.collect { case (key, Some(spill)) => key -> spill }
      PaneSpills(byRow, PaneSpills.reachOf(byRow.values))
    else
      val byRow = painted.foldLeft(previous.byRow) {
        case (spills, (key, spill)) =>
          spill.fold(spills - key)(spills.updated(key, _))
      }
      val reach = previous.reachPx.max(PaneSpills.reachOf(painted.values.flatten))
      if byRow.size <= currentCount + Slack then PaneSpills(byRow, reach)
      else
        val kept = current.iterator.flatMap(key => byRow.get(key).map(key -> _)).toMap
        PaneSpills(kept, PaneSpills.reachOf(kept.values))

/** The spill each row a frame painted showed, by pane, as [[RendererPaneContent]] measured it. */
final class PaintedRowSpills:

  private val painted = AtomicReference(Map.empty[PaneId, Map[RowKey, Option[RowSpill]]])

  def record(paneId: PaneId, key: RowKey, spill: Option[RowSpill]): Unit =
    painted.getAndUpdate(byPane =>
      byPane.updated(paneId, byPane.getOrElse(paneId, Map.empty).updated(key, spill))
    ): Unit

  def byPane: Map[PaneId, Map[RowKey, Option[RowSpill]]] = painted.get
