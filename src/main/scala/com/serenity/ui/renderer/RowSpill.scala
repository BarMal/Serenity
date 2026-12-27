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
final case class RowSpill(abovePx: Double, belowPx: Double):
  def furthest(other: RowSpill): RowSpill =
    RowSpill(abovePx.max(other.abovePx), belowPx.max(other.belowPx))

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

  /** `dirty`, and the kept rows whose ink reaches a region the frame paints again: the band of a dirty row, or one of
    * `repainted`, the rects beside the rows that the frame clears and paints again (a pane header, a spacer). Those
    * regions have lost the ink their kept neighbours put there, which is painted back under the clip that keeps it off
    * the kept pixels. A kept row with no recorded spill might reach a region beside it, so it is painted beside any.
    * Only rows within `reachPx` of a region are looked at.
    */
  def rowsToPaint(dirty: Set[Int], repainted: List[PixelRect] = Nil): Set[Int] =
    if dirty.size >= bands.length || (dirty.isEmpty && repainted.isEmpty) then dirty
    else
      val regions = dirty.toList.flatMap(row => bands.lift(row)) ++ repainted
      def overlaps(band: PixelRect, fromPx: Double, untilPx: Double): Boolean =
        untilPx > fromPx && regions.exists(region =>
          region.yPx < untilPx && region.bottomPx > fromPx && region.xPx < band.rightPx && region.rightPx > band.xPx
        )
      def reaches(row: Int): Boolean =
        val band = bands(row)
        spillOf(row) match
          case Some(spill) =>
            overlaps(band, band.bottomPx, band.bottomPx + spill.belowPx) ||
            overlaps(band, band.yPx - spill.abovePx, band.yPx)
          case None =>
            overlaps(band, band.bottomPx, band.bottomPx + band.heightPx) ||
            overlaps(band, band.yPx - band.heightPx, band.yPx)
      dirty ++ candidates(dirty, repainted).diff(dirty).filter(reaches)

  /** The rows whose ink could reach a dirty row's band or one of `repainted`: those near it in its own column. */
  private[renderer] def candidates(dirty: Set[Int], repainted: List[PixelRect]): Set[Int] =
    dirty.flatMap(near) ++ repainted.flatMap(beside)

  /** The rows beside `row` in its column and those further away whose band is within [[reachPx]] of it. A column-mode
    * pane numbers its rows across the columns, so the row numbered next to a column's first or last is in the column
    * beside it, not above or below.
    */
  private def near(row: Int): Iterable[Int] =
    bands.lift(row).fold(Iterable.empty[Int]) { band =>
      def inColumn(other: Int): Boolean = PaneRowInk.sharesColumn(bands(other), band)
      val above =
        (row - 1 to 0 by -1)
          .takeWhile(other => inColumn(other) && (other == row - 1 || bands(other).bottomPx + reachPx > band.yPx))
      val below =
        (row + 1 until bands.length)
          .takeWhile(other => inColumn(other) && (other == row + 1 || bands(other).yPx - reachPx < band.bottomPx))
      above ++ below
    }

  /** The rows of the columns under `region` whose ink could reach it: within [[reachPx]] of it, or the row next to it.
    */
  private def beside(region: PixelRect): Iterable[Int] =
    val under = rowsUnder(region)
    val above = under.findLast(bands(_).bottomPx <= region.yPx)
    val below = under.find(bands(_).yPx >= region.bottomPx)
    under.filter(row =>
      above.contains(row) || below.contains(row) ||
        (bands(row).yPx - reachPx < region.bottomPx && bands(row).bottomPx + reachPx > region.yPx)
    )

  /** The rows in the columns under `region`, in order, as unboxed Ints: a frame asks this of every band for every
    * region it repaints.
    */
  private def rowsUnder(region: PixelRect): scala.collection.immutable.ArraySeq[Int] =
    val rows = scala.collection.mutable.ArrayBuilder.ofInt()
    @annotation.tailrec
    def scan(row: Int): Unit =
      if row < bands.length then
        if PaneRowInk.sharesColumn(bands(row), region) then rows += row
        scan(row + 1)
    scan(0)
    scala.collection.immutable.ArraySeq.unsafeWrapArray(rows.result())

object PaneRowInk:

  /** Whether two rects share some x: one above the other, not in columns side by side. */
  private[renderer] def sharesColumn(a: PixelRect, b: PixelRect): Boolean = a.xPx < b.rightPx && b.xPx < a.rightPx

/** What a pane's rows spilled when they were last painted, by row, and as far as any of them reaches; and whether every
  * row the last frame showed has its ink inside its band ([[RowSpillMemory.settled]]).
  */
final case class PaneSpills(byRow: Map[RowKey, RowSpill], reachPx: Double, shownInside: Boolean = false):
  def spillOf(key: RowKey): Option[RowSpill] = byRow.get(key)

object PaneSpills:
  val Empty: PaneSpills = PaneSpills(Map.empty, 0.0)

  private[renderer] def reachOf(spills: Iterable[RowSpill]): Double =
    spills.foldLeft(0.0)((reach, spill) => reach.max(spill.abovePx).max(spill.belowPx))

/** What a frame needs of the row-ink machinery for one pane (#2662): with every row it shows dirty nothing is kept;
  * with every row the surface holds last painted inside its band, no ink in the kept bands reaches past them (a kept
  * row's pixels are a held row's), so no kept row needs painting beside a redrawn one and none needs repair unless a
  * redrawn row now paints past its own; otherwise the full path.
  */
enum RowInkMode:
  case AllDirty
  case Quiet
  case Reaching

object RowInkMode:

  /** `rows` is how many rows the pane shows; `heldInside` whether every row of the frame whose pixels the surface holds
    * has its ink inside its band, as that frame was remembered.
    */
  def of(rows: Int, dirty: Set[Int], heldInside: Boolean): RowInkMode =
    if dirty.size >= rows then AllDirty
    else if heldInside then Quiet
    else Reaching

/** The spills a surface's rows were last painted with, carried from frame to frame: a kept row's pixels are those of
  * its last paint, so its spill is that paint's.
  */
object RowSpillMemory:

  /** Rows a pane may have remembered, beyond those it shows, before the ones it no longer shows are dropped. */
  private val Slack = 64

  /** `after` (the spills after a frame, [[next]]) with whether every row the frame showed now has its ink inside its
    * band. A frame planned quiet kept only rows whose pixels were held ones inside their bands, and one with every row
    * dirty kept none, so either leaves every row inside when every row it painted measured inside. A frame on the full
    * path may have kept rows whose ink reaches, so its rows are read one by one; that is how a pane becomes quiet.
    */
  def settled(
    after: PaneSpills,
    mode: RowInkMode,
    shown: => Iterable[RowKey],
    painted: Map[RowKey, Option[RowSpill]]
  ): PaneSpills =
    val inside = mode match
      case RowInkMode.Quiet | RowInkMode.AllDirty => painted.valuesIterator.forall(_.contains(RowSpill.Inside))
      case RowInkMode.Reaching                    => shown.forall(key => after.byRow.get(key).contains(RowSpill.Inside))
    after.copy(shownInside = inside)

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

  /** Adds ink painted over a row after its own, a chapter ghost's: the row reaches as far as either does, and a row
    * either painted with ink that could not be placed is unknown.
    */
  def include(paneId: PaneId, key: RowKey, spill: Option[RowSpill]): Unit =
    painted.getAndUpdate { byPane =>
      val rows = byPane.getOrElse(paneId, Map.empty)
      val merged = rows
        .get(key)
        .fold(spill)(earlier =>
          for
            before <- earlier
            added  <- spill
          yield before.furthest(added)
        )
      byPane.updated(paneId, rows.updated(key, merged))
    }: Unit

  def byPane: Map[PaneId, Map[RowKey, Option[RowSpill]]] = painted.get

/** A strip of a kept row's band where a redrawn row's ink was before this frame or is now, and the rows whose ink lands
  * in it. The frame clipped the redraw off the kept band, so the strip still shows the old ink: it is cleared and the
  * rows painted again into it, in their order, as a frame drawn from scratch paints them (#2882).
  */
final case class SpillRepair(strip: PixelRect, rows: Set[Int])

object SpillRepair:

  /** The strips the rows `redrawn` leave to repair, top to bottom. `painted` is the spill each painted row showed this
    * frame, `ink` what each row was last painted with; a redrawn row whose ink cannot be placed, then or now, may have
    * reached anywhere in the rows beside it.
    */
  def of(ink: PaneRowInk, redrawn: Set[Int], painted: Int => Option[RowSpill]): List[SpillRepair] =
    val bands                   = ink.bands
    def kept(row: Int): Boolean = bands.isDefinedAt(row) && !redrawn.contains(row)
    // How far past its band a row's ink reaches now: a redrawn row's as painted, a kept row's as last painted.
    def nowReach(row: Int): Option[RowSpill] = if redrawn.contains(row) then painted(row) else ink.spillOf(row)

    val strips = redrawn.toList.flatMap { row =>
      val band = bands(row)
      val (above, below) = (ink.spillOf(row), painted(row)) match
        case (Some(before), Some(now)) =>
          (Some(before.abovePx.max(now.abovePx)), Some(before.belowPx.max(now.belowPx)))
        case _ => (None, None)
      val upward   = keptWithin(bands, kept, row, -1, above.map(px => band.yPx - px))
      val downward = keptWithin(bands, kept, row, +1, below.map(px => band.bottomPx + px))
      upward ++ downward
    }
    strips
      .groupMapReduce(_._1)(_._2)((a, b) => covering(a, b))
      .toList
      .sortBy(_._2.yPx)
      .map { (row, strip) =>
        val inking = bands.indices.filter { other =>
          other == row || {
            val band = bands(other)
            PaneRowInk.sharesColumn(band, strip) && (nowReach(other) match
              case Some(spill) => band.yPx - spill.abovePx < strip.bottomPx && band.bottomPx + spill.belowPx > strip.yPx
              case None        => math.abs(other - row) == 1)
          }
        }
        SpillRepair(strip, inking.toSet)
      }

  /** The kept rows from `row` towards `step` and the strip of each that ink reaching to `limitPx` covers: the whole of
    * the next row when the reach is unknown. Only rows in `row`'s column count: a column-mode pane numbers its rows
    * across the columns, so the row numbered before a column's first is the bottom of the column beside it.
    */
  private def keptWithin(
    bands: Vector[PixelRect],
    kept: Int => Boolean,
    row: Int,
    step: Int,
    limitPx: Option[Double]
  ): List[(Int, PixelRect)] =
    val column                        = bands(row)
    def inColumn(other: Int): Boolean = bands.isDefinedAt(other) && PaneRowInk.sharesColumn(bands(other), column)
    limitPx match
      case None =>
        val next = row + step
        Option.when(kept(next) && inColumn(next))(next -> bands(next)).toList
      case Some(limit) =>
        Iterator
          .iterate(row + step)(_ + step)
          .takeWhile(inColumn)
          .takeWhile(other => if step < 0 then bands(other).bottomPx > limit else bands(other).yPx < limit)
          .filter(kept)
          .map { other =>
            val band = bands(other)
            val top =
              if step < 0 then band.yPx.max(math.floor(limit).toInt) else band.yPx
            val bottom =
              if step < 0 then band.bottomPx else band.bottomPx.min(math.ceil(limit).toInt)
            other -> band.copy(yPx = top, heightPx = bottom - top)
          }
          .filter(_._2.heightPx > 0)
          .toList

  private def covering(a: PixelRect, b: PixelRect): PixelRect =
    val top    = a.yPx.min(b.yPx)
    val bottom = a.bottomPx.max(b.bottomPx)
    a.copy(yPx = top, heightPx = bottom - top)
