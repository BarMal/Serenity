package com.serenity.testkit

import java.util.Arrays

import com.serenity.ui.renderer.FrameImage
import org.scalatest.matchers.{MatchResult, Matcher}

/** A frame's device pixels as `0xAARRGGBB` ints, row by row from the top, for specs that compare or inspect pixels
  * without AWT. Equal frames have the same size and the same ints, alpha included; the pixels are copied in and out, so
  * no later write to an array changes what a frame holds.
  */
final class ArgbPixels private (val widthPx: Int, val heightPx: Int, private val pixels: Array[Int]):

  def argbAt(x: Int, y: Int): Int =
    require(x >= 0 && x < widthPx && y >= 0 && y < heightPx, s"($x,$y) is outside a ${widthPx}x$heightPx frame")
    pixels(y * widthPx + x)

  /** The colour without its alpha, as the pixel specs read `BufferedImage.getRGB(x, y) & 0xffffff`. */
  def rgbAt(x: Int, y: Int): Int = argbAt(x, y) & 0xffffff

  def argb: Array[Int] = pixels.clone()

  /** The pixels themselves, for testkit helpers that only read them. */
  private[testkit] def shared: Array[Int] = pixels

  def region(x: Int, y: Int, width: Int, height: Int): ArgbPixels =
    require(
      x >= 0 && y >= 0 && width >= 0 && height >= 0 && x + width <= widthPx && y + height <= heightPx,
      s"a ${width}x$height region at ($x,$y) leaves a ${widthPx}x$heightPx frame"
    )
    val copied = new Array[Int](width * height)
    (0 until height).foreach(row => System.arraycopy(pixels, (y + row) * widthPx + x, copied, row * width, width))
    new ArgbPixels(width, height, copied)

  /** The first pixel, reading rows from the top and each from the left, whose ARGB differs from `other`'s. */
  def firstDifference(other: ArgbPixels): Option[(Int, Int)] =
    require(sameSize(other), s"a ${widthPx}x$heightPx frame against a ${other.widthPx}x${other.heightPx} one")
    Arrays.mismatch(pixels, other.pixels) match
      case -1    => None
      case index => Some((index % widthPx, index / widthPx))

  private def sameSize(other: ArgbPixels): Boolean = widthPx == other.widthPx && heightPx == other.heightPx

  private def differingCount(other: ArgbPixels): Int =
    pixels.indices.count(i => pixels(i) != other.pixels(i))

  override def equals(that: Any): Boolean = that match
    case other: ArgbPixels => sameSize(other) && Arrays.equals(pixels, other.pixels)
    case _                 => false

  override def hashCode: Int = 31 * (31 * widthPx + heightPx) + Arrays.hashCode(pixels)

  // A failed `shouldBe` prints both sides; listing millions of ints there would bury the failure.
  override def toString: String = f"ArgbPixels(${widthPx}x$heightPx, content #${Arrays.hashCode(pixels)}%08x)"

object ArgbPixels:

  def apply(widthPx: Int, heightPx: Int, argb: Array[Int]): ArgbPixels =
    adopting(widthPx, heightPx, argb.clone())

  /** The pixels a window shows for an opaque `frame`, alpha read as opaque, as AWT reads them. A translucent frame
    * holds premultiplied colours, which AWT unpremultiplies with its own rounding, so it is refused rather than
    * guessed.
    */
  def ofOpaque(frame: FrameImage): ArgbPixels =
    require(frame.opaque, s"a translucent ${frame.widthPx}x${frame.heightPx} frame holds premultiplied colours")
    adopting(frame.widthPx, frame.heightPx, frame.argb.take(frame.widthPx * frame.heightPx).map(0xff000000 | _))

  /** Takes `argb` itself rather than a copy: the caller made it for this frame and keeps no reference to it. */
  private[serenity] def adopting(widthPx: Int, heightPx: Int, argb: Array[Int]): ArgbPixels =
    require(widthPx >= 0 && heightPx >= 0, s"a ${widthPx}x$heightPx frame")
    require(
      argb.length == widthPx * heightPx,
      s"a ${widthPx}x$heightPx frame holds ${widthPx * heightPx} pixels, not ${argb.length}"
    )
    new ArgbPixels(widthPx, heightPx, argb)

  /** Passes when the frames are equal; a failure names how many pixels differ and the first of them, with both colours.
    */
  def haveSamePixelsAs(expected: ArgbPixels): Matcher[ArgbPixels] = actual =>
    val failure =
      if !actual.sameSize(expected) then
        s"a ${actual.widthPx}x${actual.heightPx} frame where a ${expected.widthPx}x${expected.heightPx} frame was expected"
      else
        actual.firstDifference(expected).fold("") { (x, y) =>
          f"${actual.widthPx}x${actual.heightPx} frames differ at ${actual.differingCount(expected)} px, first at ($x,$y): " +
            f"${actual.argbAt(x, y)}%08x where ${expected.argbAt(x, y)}%08x was expected"
        }
    MatchResult(actual == expected, failure, s"$actual has the same pixels as $expected")
