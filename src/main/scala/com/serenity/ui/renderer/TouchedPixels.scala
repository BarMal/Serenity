package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import scala.annotation.tailrec

import com.serenity.ui.layout.PixelRect

/** Which logical pixels of the cleared part of a frame something has painted since, a bit for each. Anything outside
  * what was cleared is left out: no question about it depends on this.
  */
final private[ui] class TouchedPixels(spare: TouchedPixels.Spare):
  import TouchedPixels.*

  private val grid = AtomicReference(Nothing)

  /** Nothing is touched yet in `cleared`. */
  def reset(cleared: List[PixelRect]): Unit =
    val width   = cleared.foldLeft(0)((edge, rect) => edge.max(rect.rightPx))
    val height  = cleared.foldLeft(0)((edge, rect) => edge.max(rect.bottomPx))
    val current = grid.get()
    if current.holds(width, height) then current.clear() else grid.set(spare.take(width, height))

  /** Gives the map to whoever draws the next frame; nothing is touched here from now on. */
  def release(): Unit = spare.give(grid.getAndSet(Nothing))

  def add(left: Int, top: Int, right: Int, bottom: Int): Unit =
    val current = grid.get()
    current.eachWord(left, top, right, bottom)((index, mask) => current.bits(index) = current.bits(index) | mask)
    val from = top.max(0).min(current.rows)
    java.util.Arrays.fill(current.used, from, bottom.min(current.rows).max(from), true)

  def forget(area: PixelRect): Unit =
    val current = grid.get()
    current.eachWord(area.xPx, area.yPx, area.rightPx, area.bottomPx)((index, mask) =>
      current.bits(index) = current.bits(index) & ~mask
    )

  /** The first pixel row from `top` with a touched pixel from `left` up to `right`; `bottom` when there is none. */
  @tailrec
  def firstRow(left: Int, top: Int, right: Int, bottom: Int): Int =
    if top >= bottom || rowReaches(left, right, top) then top else firstRow(left, top + 1, right, bottom)

  /** The last pixel row before `bottom` with one; `top - 1` when there is none. */
  @tailrec
  def lastRow(left: Int, top: Int, right: Int, bottom: Int): Int =
    if bottom <= top || rowReaches(left, right, bottom - 1) then bottom - 1 else lastRow(left, top, right, bottom - 1)

  private def rowReaches(left: Int, right: Int, row: Int): Boolean =
    val current = grid.get()
    row >= 0 && row < current.rows && current.used(row) &&
    current.exists(left, row, right, row + 1)((index, mask) => (current.bits(index) & mask) != 0L)

private[ui] object TouchedPixels:

  /** The map one frame is done with, for the next to use: a window draws each frame on a new surface, and a map of all
    * its pixels is 200 KB or more. Two surfaces drawn on at once never share one, as the second finds none.
    */
  final class Spare:
    private val held = AtomicReference(Nothing)

    def isEmpty: Boolean = held.get() eq Nothing

    /** A map of `width` by `height` pixels with nothing touched. */
    private[TouchedPixels] def take(width: Int, height: Int): Grid =
      val done = held.getAndSet(Nothing)
      if done.holds(width, height) then done else Grid(width, height)

    private[TouchedPixels] def give(done: Grid): Unit =
      if done.rows > 0 then
        done.clear()
        held.set(done)

  private val BitsPerWord = 64

  private def wordsFor(widthPx: Int): Int = (widthPx + BitsPerWord - 1) / BitsPerWord

  private val Nothing = Grid(0, 0)

  /** `rows` rows of `wordsPerRow` words, the leftmost pixel of a word its lowest bit. `used` says which rows may hold a
    * touched pixel, so a frame that touched a few clears and searches those alone.
    */
  final private class Grid(width: Int, val rows: Int):
    private val wordsPerRow  = wordsFor(width)
    val bits: Array[Long]    = new Array[Long](wordsPerRow * rows)
    val used: Array[Boolean] = new Array[Boolean](rows)

    def holds(width: Int, height: Int): Boolean = wordsPerRow == wordsFor(width) && rows == height

    def clear(): Unit =
      @tailrec
      def from(row: Int): Unit =
        if row < rows then
          if used(row) then
            java.util.Arrays.fill(bits, row * wordsPerRow, (row + 1) * wordsPerRow, 0L)
            used(row) = false
          from(row + 1)
      from(0)

    inline def eachWord(left: Int, top: Int, right: Int, bottom: Int)(inline change: (Int, Long) => Unit): Unit =
      val _ = exists(left, top, right, bottom) { (index, mask) =>
        change(index, mask)
        false
      }

    /** Whether `test` holds for any word the area reaches into, given its index and the area's bits in it. */
    inline def exists(left: Int, top: Int, right: Int, bottom: Int)(inline test: (Int, Long) => Boolean): Boolean =
      val from  = left.max(0)
      val until = right.min(wordsPerRow * BitsPerWord)
      val last  = bottom.min(rows)

      @tailrec
      def along(row: Int, word: Int): Boolean =
        if word * BitsPerWord >= until then false
        else
          val start = word * BitsPerWord
          val low   = -1L << (from - start).max(0)
          val high  = -1L >>> (start + BitsPerWord - until).max(0)
          test(row * wordsPerRow + word, low & high) || along(row, word + 1)

      @tailrec
      def down(row: Int): Boolean =
        if row >= last then false else along(row, from / BitsPerWord) || down(row + 1)

      from < until && down(top.max(0))
