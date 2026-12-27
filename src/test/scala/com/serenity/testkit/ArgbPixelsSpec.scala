package com.serenity.testkit

import java.awt.image.BufferedImage

import com.serenity.SkiaFrames
import com.serenity.testkit.ArgbPixels.haveSamePixelsAs
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ArgbPixelsSpec extends AnyFlatSpec with Matchers:

  private def frame(width: Int, height: Int)(argb: (Int, Int) => Int): ArgbPixels =
    ArgbPixels(width, height, Array.tabulate(width * height)(i => argb(i % width, i / width)))

  "A pixel" should "read without its alpha through rgbAt and with it through argbAt" in {
    val pixels = frame(2, 1)((x, _) => if x == 0 then 0x80336699 else 0x00ffffff)
    (pixels.rgbAt(0, 0), pixels.argbAt(0, 0)) shouldBe ((0x336699, 0x80336699))
    (pixels.rgbAt(1, 0), pixels.argbAt(1, 0)) shouldBe ((0xffffff, 0x00ffffff))
  }

  "Pixels" should "be read row by row from the top" in {
    val pixels = ArgbPixels(3, 2, Array(1, 2, 3, 4, 5, 6))
    List(pixels.argbAt(0, 0), pixels.argbAt(2, 0), pixels.argbAt(0, 1), pixels.argbAt(2, 1)) shouldBe List(1, 3, 4, 6)
  }

  they should "not change when the array they were made from is written afterwards" in {
    val source = Array(1, 2, 3, 4)
    val pixels = ArgbPixels(2, 2, source)
    source(0) = 99
    pixels.argbAt(0, 0) shouldBe 1
  }

  they should "not change when the array they hand out is written" in {
    val pixels = ArgbPixels(2, 2, Array(1, 2, 3, 4))
    val copy   = pixels.argb
    copy(3) = 99
    (copy.toList, pixels.argbAt(1, 1)) shouldBe ((List(1, 2, 3, 99), 4))
  }

  they should "refuse an array that does not hold exactly width times height pixels" in {
    an[IllegalArgumentException] should be thrownBy ArgbPixels(2, 2, Array(1, 2, 3))
    an[IllegalArgumentException] should be thrownBy ArgbPixels(2, 2, Array(1, 2, 3, 4, 5))
  }

  they should "refuse a pixel outside the frame, rather than read one from the next row" in {
    val pixels = ArgbPixels(2, 2, Array(1, 2, 3, 4))
    an[IllegalArgumentException] should be thrownBy pixels.argbAt(2, 0)
    an[IllegalArgumentException] should be thrownBy pixels.rgbAt(0, -1)
  }

  "Two frames" should "be equal when their sizes and every pixel, alpha included, are the same" in {
    val drawn = ArgbPixels(2, 2, Array(1, 2, 3, 4))
    val same  = ArgbPixels(2, 2, Array(1, 2, 3, 4))
    (drawn == same, drawn.hashCode == same.hashCode) shouldBe ((true, true))
  }

  they should "differ when one pixel differs only in alpha" in {
    ArgbPixels(1, 1, Array(0xff336699)) should not equal ArgbPixels(1, 1, Array(0x7f336699))
  }

  they should "differ when the same pixels are laid out in another shape" in {
    ArgbPixels(2, 3, Array(1, 2, 3, 4, 5, 6)) should not equal ArgbPixels(3, 2, Array(1, 2, 3, 4, 5, 6))
  }

  "A frame's description" should "name its size and not list its pixels" in {
    val large       = ArgbPixels(2000, 1000, Array.fill(2000 * 1000)(0xff102030))
    val description = large.toString
    description should include("2000x1000")
    description.length should be < 80
  }

  "The first difference" should "be the first differing pixel reading rows from the top, compared with alpha" in {
    val expected = frame(4, 3)((_, _) => 0xff000000)
    val drawn    = frame(4, 3)((x, y) => if x == 3 && y == 0 then 0x7f000000 else if y == 2 then 1 else 0xff000000)
    drawn.firstDifference(expected) shouldBe Some((3, 0))
    expected.firstDifference(expected) shouldBe None
  }

  "Matching frames that differ" should "fail naming the count, the first differing pixel and both colours" in {
    val expected = frame(4, 3)((_, _) => 0xff000000)
    val drawn    = frame(4, 3)((x, y) => if x == 1 && y >= 1 then 0xff00ff00 else 0xff000000)
    val result   = haveSamePixelsAs(expected)(drawn)
    result.matches shouldBe false
    result.failureMessage shouldBe "4x3 frames differ at 2 px, first at (1,1): ff00ff00 where ff000000 was expected"
  }

  "Matching frames of different sizes" should "fail naming both sizes" in {
    val result = haveSamePixelsAs(ArgbPixels(2, 1, Array(0, 0)))(ArgbPixels(1, 2, Array(0, 0)))
    (result.matches, result.failureMessage) shouldBe ((false, "a 1x2 frame where a 2x1 frame was expected"))
  }

  "Matching equal frames" should "pass" in {
    haveSamePixelsAs(ArgbPixels(2, 1, Array(5, 6)))(ArgbPixels(2, 1, Array(5, 6))).matches shouldBe true
  }

  "A region" should "copy the pixels of that rectangle, row by row" in {
    val pixels = frame(4, 3)((x, y) => y * 10 + x)
    pixels.region(1, 1, 2, 2) shouldBe ArgbPixels(2, 2, Array(11, 12, 21, 22))
  }

  it should "refuse a rectangle that leaves the frame" in {
    an[IllegalArgumentException] should be thrownBy frame(4, 3)((_, _) => 0).region(3, 0, 2, 1)
  }

  "A drawn Skia frame's pixels" should "read as an RGB image of them does through rgbAt, and keep the alpha it holds" in {
    val drawn = SkiaFrames.newFrame(9, 7)
    drawn.stamp(2, 3, 0x336699)
    drawn.stamp(8, 6, 0xfedcba)
    val pixels = drawn.pixels
    val raw    = drawn.rgbPixels
    val image  = new BufferedImage(9, 7, BufferedImage.TYPE_INT_RGB)
    image.setRGB(0, 0, 9, 7, raw, 0, 9)
    for
      y <- 0 until 7
      x <- 0 until 9
    do
      withClue(s"($x,$y)") {
        (pixels.rgbAt(x, y), pixels.argbAt(x, y)) shouldBe ((image.getRGB(x, y) & 0xffffff, raw(y * 9 + x)))
      }
    // An untouched pixel of a fresh raster is transparent, which the RGB image cannot say.
    (pixels.argbAt(0, 0), pixels.argbAt(2, 3)) shouldBe ((0x00000000, 0xff336699))
  }

  "An opaque frame image's pixels" should "read as AWT reads the image a window shows, whatever alpha it holds" in {
    val frame = com.serenity.ui.renderer.FrameImage(3, 2, opaque = true)
    Array(0xff336699, 0x00123456, 0x80fedcba, 0xff000000, 0x7f000001, 0x00ffffff).copyToArray(frame.argb)
    val shown = com.serenity.ui.terminal.SwingWindow.awtImage(frame).getRGB(0, 0, 3, 2, null, 0, 3)
    ArgbPixels.ofOpaque(frame) shouldBe ArgbPixels(3, 2, shown)
  }

  they should "not change when the frame's pixels are written afterwards" in {
    val frame  = com.serenity.ui.renderer.FrameImage(1, 1, opaque = true)
    val pixels = ArgbPixels.ofOpaque(frame)
    frame.argb(0) = 0xffabcdef
    pixels.argbAt(0, 0) shouldBe 0xff000000
  }

  "A translucent frame image" should "be refused, as its colours are premultiplied" in {
    an[IllegalArgumentException] should be thrownBy
      ArgbPixels.ofOpaque(com.serenity.ui.renderer.FrameImage(1, 1, opaque = false))
  }
