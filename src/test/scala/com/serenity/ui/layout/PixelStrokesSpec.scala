package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PixelStrokesSpec extends AnyFlatSpec with Matchers:

  "A straight stroke in pixel rects" should "be one rect a stroke thick, centred on its line" in {
    PixelStrokes.steppedRects(IArray(2, 10, 12, 10), 3).toList shouldBe List(2, 9, 13, 3)
    PixelStrokes.steppedRects(IArray(5, 1, 5, 9), 2).toList shouldBe List(4, 1, 2, 10)
  }

  it should "come out the same drawn either way along its line" in {
    PixelStrokes.steppedRects(IArray(12, 10, 2, 10), 3).toList shouldBe
      PixelStrokes.steppedRects(IArray(2, 10, 12, 10), 3).toList
  }

  "A diagonal stroke in pixel rects" should "be a stroke-sized square at each of its steps, both ends included" in {
    val rects = PixelStrokes.steppedRects(IArray(0, 0, 4, 4), 1).grouped(4).map(_.toList).toList
    rects shouldBe (0 to 4).map(step => List(step, step, 1, 1)).toList
  }

  "Several strokes" should "be the rects of each in turn" in {
    val bar   = IArray(2, 10, 12, 10)
    val cross = IArray(0, 0, 4, 4)
    PixelStrokes.steppedRects(bar ++ cross, 1).toList shouldBe
      (PixelStrokes.steppedRects(bar, 1) ++ PixelStrokes.steppedRects(cross, 1)).toList
  }

  "No strokes" should "be no rects" in {
    PixelStrokes.steppedRects(IArray.empty[Int], 2).toList shouldBe empty
  }
