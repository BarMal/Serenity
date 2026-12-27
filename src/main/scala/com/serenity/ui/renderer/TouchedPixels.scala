package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import scala.annotation.tailrec

import com.serenity.ui.layout.PixelRect

/** Which logical pixels of the cleared part of a frame something has painted since, a bit for each. Anything outside
  * what was cleared is left out: no question about it depends on this.
  */
final private[renderer] class TouchedPixels:
  import TouchedPixels.*

  private val grid = AtomicReference(Grid(0, 0, Array.emptyLongArray))

  /** Nothing is touched yet in `cleared`. */
  def reset(cleared: List[PixelRect]): Unit =
    val width   = cleared.foldLeft(0)((edge, rect) => edge.max(rect.rightPx))
    val height  = cleared.foldLeft(0)((edge, rect) => edge.max(rect.bottomPx))
    val current = grid.get()
    if current.wordsPerRow == wordsFor(width) && current.rows == height then java.util.Arrays.fill(current.bits, 0L)
    else grid.set(Grid(wordsFor(width), height, new Array[Long](wordsFor(width) * height)))

  def add(left: Int, top: Int, right: Int, bottom: Int): Unit =
    val current = grid.get()
    val _ = current.exists(left, top, right, bottom) { (index, mask) =>
      current.bits(index) = current.bits(index) | mask
      false
    }

  def forget(area: PixelRect): Unit =
    val current = grid.get()
    val _ = current.exists(area.xPx, area.yPx, area.rightPx, area.bottomPx) { (index, mask) =>
      current.bits(index) = current.bits(index) & ~mask
      false
    }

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
    current.exists(left, row, right, row + 1)((index, mask) => (current.bits(index) & mask) != 0L)

private[renderer] object TouchedPixels:

  private val BitsPerWord = 64

  private def wordsFor(widthPx: Int): Int = (widthPx + BitsPerWord - 1) / BitsPerWord

  /** `rows` rows of `wordsPerRow` words, the leftmost pixel of a word its lowest bit. */
  final private class Grid(val wordsPerRow: Int, val rows: Int, val bits: Array[Long]):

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
