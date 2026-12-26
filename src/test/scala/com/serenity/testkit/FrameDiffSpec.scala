package com.serenity.testkit

import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FrameDiffSpec extends AnyFlatSpec with Matchers:

  private def filled(width: Int, height: Int, rgb: Int): ArgbPixels =
    ArgbPixels(width, height, Array.fill(width * height)(0xff000000 | rgb))

  private def withPixels(frame: ArgbPixels, changed: Map[(Int, Int), Int]): ArgbPixels =
    ArgbPixels(
      frame.widthPx,
      frame.heightPx,
      Array.tabulate(frame.widthPx * frame.heightPx) { i =>
        val (x, y) = (i % frame.widthPx, i / frame.widthPx)
        changed.get((x, y)).fold(frame.argbAt(x, y))(0xff000000 | _)
      }
    )

  /** What the pixel specs computed before this helper: every column in turn, the pixels of each top to bottom. */
  private def reference(drawn: ArgbPixels, expected: ArgbPixels): Seq[(Int, Int)] =
    for
      x <- 0 until drawn.widthPx
      y <- 0 until drawn.heightPx
      if drawn.rgbAt(x, y) != expected.rgbAt(x, y)
    yield (x, y)

  "Two frames with the same colours" should "have no differing pixels" in {
    FrameDiff.differing(filled(7, 5, 0x336699), filled(7, 5, 0x336699)) shouldBe empty
  }

  "A frame with one pixel changed" should "name exactly that pixel" in {
    val drawn = withPixels(filled(7, 5, 0x336699), Map((4, 3) -> 0x336698))
    FrameDiff.differing(drawn, filled(7, 5, 0x336699)) shouldBe Seq((4, 3))
  }

  "The last pixel of the last row" should "be compared as well" in {
    val drawn = withPixels(filled(7, 5, 0x000000), Map((6, 4) -> 0x010000))
    FrameDiff.differing(drawn, filled(7, 5, 0x000000)) shouldBe Seq((6, 4))
  }

  "Pixel arrays with the same colours" should "have no differing pixels, whatever the alpha byte holds" in {
    val drawn = Array.fill(12)(0x80123456)
    FrameDiff.differing(drawn, Array.fill(12)(0xff123456), 4, 3) shouldBe empty
  }

  "Pixel arrays that differ" should "name the pixels by column and row, column by column" in {
    val drawn = Array.fill(12)(0xff000000)
    List((3, 0), (1, 2), (1, 1)).foreach((x, y) => drawn(y * 4 + x) = 0xff000001)
    FrameDiff.differing(drawn, Array.fill(12)(0xff000000), 4, 3) shouldBe Seq((1, 1), (1, 2), (3, 0))
  }

  "Pixel arrays that do not fill the frame they are said to" should "be refused" in {
    val error = intercept[IllegalArgumentException](FrameDiff.differing(Array.fill(11)(0), Array.fill(12)(0), 4, 3))
    error.getMessage should include("4x3")
  }

  "Random frames" should "give the pixels the earlier loop gave, whether or not they differ" in {
    val random = Random(7)
    (1 to 40).foreach { round =>
      val (width, height) = (1 + random.nextInt(24), 1 + random.nextInt(24))
      val expected        = filled(width, height, random.nextInt(0x1000000))
      val changed = (0 until random.nextInt(6))
        .map(_ => (random.nextInt(width), random.nextInt(height)) -> random.nextInt(0x1000000))
        .toMap
      val drawn = withPixels(expected, changed)
      withClue(s"round $round ${width}x$height: ") {
        FrameDiff.differing(drawn, expected) shouldBe reference(drawn, expected)
      }
    }
  }

  "Frames of ARGB pixels with the same colours" should "have no differing pixels, whatever their alpha holds" in {
    val translucent = ArgbPixels(4, 3, Array.fill(12)(0x80123456))
    FrameDiff.differing(translucent, ArgbPixels(4, 3, Array.fill(12)(0xff123456))) shouldBe empty
  }

  "Frames of ARGB pixels that differ" should "name the pixels column by column, as the array overload does" in {
    val drawn = Array.fill(12)(0xff000000)
    List((3, 0), (1, 2), (1, 1)).foreach((x, y) => drawn(y * 4 + x) = 0xff000001)
    FrameDiff.differing(ArgbPixels(4, 3, drawn), ArgbPixels(4, 3, Array.fill(12)(0xff000000))) shouldBe
      Seq((1, 1), (1, 2), (3, 0))
  }

  "Frames of ARGB pixels of different sizes" should "be refused" in {
    val error = intercept[IllegalArgumentException](
      FrameDiff.differing(ArgbPixels(4, 3, Array.fill(12)(0)), ArgbPixels(3, 4, Array.fill(12)(0)))
    )
    error.getMessage should include("4x3")
    error.getMessage should include("3x4")
  }
