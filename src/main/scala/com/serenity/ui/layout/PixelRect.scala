package com.serenity.ui.layout

/** An axis-aligned rectangle in logical (device-scale independent) pixels. */
final case class PixelRect(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int):

  def rightPx: Int = xPx + widthPx

  def bottomPx: Int = yPx + heightPx

  def contains(pixelX: Int, pixelY: Int): Boolean =
    pixelX >= xPx && pixelX < rightPx && pixelY >= yPx && pixelY < bottomPx

  /** Whether this rectangle shares any pixels with `other`. Touching edges (zero-area overlap) do not count. */
  def intersects(other: PixelRect): Boolean =
    xPx < other.rightPx && other.xPx < rightPx && yPx < other.bottomPx && other.yPx < bottomPx

  /** The pixels both rectangles cover, if any. */
  def intersection(other: PixelRect): Option[PixelRect] =
    val left   = xPx.max(other.xPx)
    val top    = yPx.max(other.yPx)
    val right  = rightPx.min(other.rightPx)
    val bottom = bottomPx.min(other.bottomPx)
    Option.when(left < right && top < bottom)(PixelRect(left, top, right - left, bottom - top))

  def areaPx: Long = widthPx.toLong * heightPx

  /** What of this rectangle `hole` does not cover, in pieces that share no pixel. */
  def outside(hole: PixelRect): List[PixelRect] =
    intersection(hole).fold(List(this)) { cut =>
      List(
        PixelRect(xPx, yPx, widthPx, cut.yPx - yPx),
        PixelRect(xPx, cut.bottomPx, widthPx, bottomPx - cut.bottomPx),
        PixelRect(xPx, cut.yPx, cut.xPx - xPx, cut.heightPx),
        PixelRect(cut.rightPx, cut.yPx, rightPx - cut.rightPx, cut.heightPx)
      ).filter(piece => piece.widthPx > 0 && piece.heightPx > 0)
    }

  /** The smallest rectangle covering both, used to fold a set of dirty rows into one repaint region. */
  def union(other: PixelRect): PixelRect =
    val left   = math.min(xPx, other.xPx)
    val top    = math.min(yPx, other.yPx)
    val right  = math.max(rightPx, other.rightPx)
    val bottom = math.max(bottomPx, other.bottomPx)
    PixelRect(left, top, right - left, bottom - top)

object PixelRect:

  def unionOf(rects: Iterable[PixelRect]): Option[PixelRect] =
    rects.reduceOption(_.union(_))

  /** How many separate rects a repaint is split into before [[coalesced]] gives up and covers their union: each rect is
    * its own blit, and past a handful the per-blit cost outweighs the pixels left out between them.
    */
  val RepaintRectLimit: Int = 8

  /** A union over this many times the area of its two rects is mostly pixels neither covers, as of a scrollbar's column
    * and a row that meets it: those stay two rects.
    */
  private val WorthJoining = 2

  /** `rects` as pieces that share no pixel: a pair that overlaps or shares an edge is merged into its union, unless
    * that is mostly pixels neither covers ([[WorthJoining]]). Empty rects are dropped. More than `maxRects` pieces fall
    * back to the union of them all.
    */
  def coalesced(rects: Iterable[PixelRect], maxRects: Int): List[PixelRect] =
    val joined = rects.iterator
      .filter(rect => rect.widthPx > 0 && rect.heightPx > 0)
      .toList
      .sortBy(rect => (rect.yPx, rect.xPx))
      .foldLeft(List.empty[PixelRect])(absorb)
    val pieces = apart(joined)
    if pieces.sizeIs > maxRects then unionOf(pieces).toList
    else pieces.sortBy(rect => (rect.yPx, rect.xPx))

  @annotation.tailrec
  private def absorb(merged: List[PixelRect], rect: PixelRect): List[PixelRect] =
    merged.find(held => touches(rect)(held) && isWorthJoining(rect, held)) match
      case Some(held) => absorb(merged.filterNot(_ eq held), rect.union(held))
      case None       => rect :: merged

  /** `rects` with the pixels two share left to the larger one. Nothing is joined here, so that no piece cut off can be
    * joined back on.
    */
  private def apart(rects: List[PixelRect]): List[PixelRect] =
    rects.sortBy(-_.areaPx).foldLeft(List.empty[PixelRect]) { (kept, rect) =>
      kept ++ kept.foldLeft(List(rect))((pieces, held) => pieces.flatMap(_.outside(held)))
    }

  private def isWorthJoining(a: PixelRect, b: PixelRect): Boolean =
    a.union(b).areaPx <= WorthJoining * (a.areaPx + b.areaPx)

  /** Overlapping, or abutting along a shared stretch of edge; rects meeting only at a corner stay apart, since their
    * union would cover two empty quadrants.
    */
  private def touches(a: PixelRect)(b: PixelRect): Boolean =
    val xOverlap = a.xPx < b.rightPx && b.xPx < a.rightPx
    val yOverlap = a.yPx < b.bottomPx && b.yPx < a.bottomPx
    val xMeet    = a.xPx <= b.rightPx && b.xPx <= a.rightPx
    val yMeet    = a.yPx <= b.bottomPx && b.yPx <= a.bottomPx
    (xOverlap && yMeet) || (yOverlap && xMeet)

  /** The pixels of `bounds` no rectangle in `holes` covers, as disjoint rectangles: horizontal bands split at every
    * hole edge, with vertically adjacent bands of the same shape merged into one.
    *
    * The rows are swept once, top to bottom, keeping only the holes that cross the band being built: a frame that keeps
    * rows hands in a hole per kept row, and a pass over all of them for every band was bands times holes.
    */
  def uncoveredWithin(bounds: PixelRect, holes: List[PixelRect]): List[PixelRect] =
    val clipped = joinedColumnRuns(clippedAll(bounds, holes))
    val edges   = rowEdges(bounds, clipped)
    val bands = Iterator.range(0, edges.length - 1).foldLeft(List.empty[Band]) { (bands, row) =>
      val top = edges(row)
      bands.joinedWith(Band(top, edges(row + 1), spansAcross(bounds.xPx, bounds.rightPx, clipped, top)))
    }
    bands.reverse.flatMap { band =>
      band.spans.grouped(2).map(span => PixelRect(span(0), band.top, span(1) - span(0), band.bottom - band.top))
    }

  /** `rects` with each stack of one x and width that overlap or abut joined into one, in no particular order: a frame
    * keeping rows hands in a rect per row, and every rect and every edge between two is another pass for whatever reads
    * them. The pixels covered are the same.
    */
  def joinedColumnRuns(rects: Array[PixelRect]): Array[PixelRect] =
    if rects.length < 2 then rects
    else
      val sorted = rects.sorted(using ByColumn)
      val runs   = scala.collection.mutable.ArrayBuilder.make[PixelRect]
      @annotation.tailrec
      def join(index: Int, run: PixelRect): Unit =
        if index == sorted.length then runs += run
        else
          val rect = sorted(index)
          if rect.xPx == run.xPx && rect.widthPx == run.widthPx && rect.yPx <= run.bottomPx then
            join(index + 1, run.copy(heightPx = math.max(run.bottomPx, rect.bottomPx) - run.yPx))
          else
            runs += run
            join(index + 1, rect)
      join(1, sorted(0))
      runs.result()

  /** By left edge, then width, then top, comparing the Ints themselves: a tuple key is built afresh for every
    * comparison.
    */
  private object ByColumn extends Ordering[PixelRect]:

    def compare(a: PixelRect, b: PixelRect): Int =
      val byLeft = Integer.compare(a.xPx, b.xPx)
      if byLeft != 0 then byLeft
      else
        val byWidth = Integer.compare(a.widthPx, b.widthPx)
        if byWidth != 0 then byWidth else Integer.compare(a.yPx, b.yPx)

  /** The parts of `holes` inside `bounds`, as [[clippedTo]] gives them, without an `Option` for each. */
  private def clippedAll(bounds: PixelRect, holes: List[PixelRect]): Array[PixelRect] =
    val clipped = scala.collection.mutable.ArrayBuilder.make[PixelRect]
    holes.foreach { hole =>
      val left   = hole.xPx.max(bounds.xPx)
      val top    = hole.yPx.max(bounds.yPx)
      val right  = hole.rightPx.min(bounds.rightPx)
      val bottom = hole.bottomPx.min(bounds.bottomPx)
      if left < right && top < bottom then clipped += PixelRect(left, top, right - left, bottom - top)
    }
    clipped.result()

  /** The heights `bounds` and its `clipped` holes start or end at, each once, top to bottom. */
  private def rowEdges(bounds: PixelRect, clipped: Array[PixelRect]): Array[Int] =
    val all = Array.tabulate(clipped.length * 2 + 2) {
      case 0 => bounds.yPx
      case 1 => bounds.bottomPx
      case i => if i % 2 == 0 then clipped(i / 2 - 1).yPx else clipped(i / 2 - 1).bottomPx
    }
    java.util.Arrays.sort(all)
    val distinct = scala.collection.mutable.ArrayBuilder.ofInt()
    @annotation.tailrec
    def keep(index: Int): Unit =
      if index < all.length then
        if index == 0 || all(index) != all(index - 1) then distinct += all(index)
        keep(index + 1)
    keep(0)
    distinct.result()

  /** The rows from `top` to `bottom`, with the stretches across them no hole covers: left and right edges, alternating,
    * left to right.
    */
  final private case class Band(top: Int, bottom: Int, spans: Array[Int]):
    def hasSameSpansAs(other: Band): Boolean = java.util.Arrays.equals(spans, other.spans)

  extension (bands: List[Band])

    private def joinedWith(band: Band): List[Band] =
      bands match
        case latest :: earlier if latest.bottom == band.top && latest.hasSameSpansAs(band) =>
          latest.copy(bottom = band.bottom) :: earlier
        case _ => band :: bands

  def clippedTo(bounds: PixelRect)(rect: PixelRect): Option[PixelRect] =
    val left   = rect.xPx.max(bounds.xPx)
    val top    = rect.yPx.max(bounds.yPx)
    val right  = rect.rightPx.min(bounds.rightPx)
    val bottom = rect.bottomPx.min(bounds.bottomPx)
    Option.when(left < right && top < bottom)(PixelRect(left, top, right - left, bottom - top))

  /** The stretches of `left` to `right` that the holes crossing the height `top` leave bare, as left and right edges,
    * alternating. A hole crosses the heights from its top to just above its bottom.
    */
  private def spansAcross(left: Int, right: Int, holes: Array[PixelRect], top: Int): Array[Int] =
    val keys = coveredAt(holes, top)
    java.util.Arrays.sort(keys)
    val spans = scala.collection.mutable.ArrayBuilder.ofInt()
    @annotation.tailrec
    def bare(index: Int, cursor: Int): Int =
      if index == keys.length then cursor
      else
        val coveredLeft = (keys(index) >> 32).toInt
        if coveredLeft > cursor then
          spans += cursor
          spans += coveredLeft
        bare(index + 1, cursor.max(((keys(index) & 0xffffffffL) + Int.MinValue).toInt))
    val cursor = bare(0, left)
    if cursor < right then
      spans += cursor
      spans += right
    spans.result()

  /** The [[spanKey]] of each hole crossing the height `top`: from its top to just above its bottom. */
  private def coveredAt(holes: Array[PixelRect], top: Int): Array[Long] =
    val keys = scala.collection.mutable.ArrayBuilder.ofLong()
    holes.foreach(hole => if hole.yPx <= top && hole.bottomPx > top then keys += spanKey(hole.xPx, hole.rightPx))
    keys.result()

  /** Orders by left, then right, as a pair of Ints would, without boxing one. */
  private def spanKey(left: Int, right: Int): Long = (left.toLong << 32) | (right.toLong - Int.MinValue)
