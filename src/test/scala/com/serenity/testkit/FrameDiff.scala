package com.serenity.testkit

import scala.annotation.tailrec

/** Which pixels of two equally sized frames differ in colour.
  *
  * The pixel specs compare a frame with a cold one after every step, and a frame that matches is the common case. A
  * match is found by one pass over the pixel arrays in memory order; the coordinates are listed only when something
  * differs, in the order the specs' own loops produced them (column by column, each top to bottom), so a failure reads
  * as it did.
  */
object FrameDiff:

  private val colour = 0xffffff

  def differing(drawn: ArgbPixels, expected: ArgbPixels): Seq[(Int, Int)] =
    require(
      drawn.widthPx == expected.widthPx && drawn.heightPx == expected.heightPx,
      s"frames differ in size: ${drawn.widthPx}x${drawn.heightPx} against ${expected.widthPx}x${expected.heightPx}"
    )
    differing(drawn.shared, expected.shared, drawn.widthPx, drawn.heightPx)

  /** The same for frames already read as `0xAARRGGBB` pixels, one row after another. */
  def differing(actual: Array[Int], expected: Array[Int], width: Int, height: Int): Seq[(Int, Int)] =
    val count = width * height
    require(
      actual.length >= count && expected.length >= count,
      s"a ${width}x$height frame needs $count pixels, got ${actual.length} and ${expected.length}"
    )
    if firstDifference(actual, expected, 0, count) < 0 then Vector.empty
    else
      for
        x <- 0 until width
        y <- 0 until height
        if ((actual(y * width + x) ^ expected(y * width + x)) & colour) != 0
      yield (x, y)

  @tailrec
  private def firstDifference(actual: Array[Int], expected: Array[Int], from: Int, until: Int): Int =
    if from == until then -1
    else if ((actual(from) ^ expected(from)) & colour) != 0 then from
    else firstDifference(actual, expected, from + 1, until)
