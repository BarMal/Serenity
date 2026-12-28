package com.serenity.ui.skia

import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** At 1.25x the edge at logical row 21 falls a quarter into device row 26. */
class SplitPixelClearSpec extends AnyFlatSpec with Matchers:

  private val above = PixelRect(0, 0, 40, 21)
  private val below = PixelRect(0, 21, 40, 19)

  private def clearedRows(smoothed: List[PixelRect]): (List[(Double, Double)], List[PixelRect]) =
    val (pieces, split) = SplitPixelClear.areas(List(below), smoothed, 1.25, 1.25)
    (pieces.map((_, y, _, height) => (y * 1.25, (y + height) * 1.25)), split)

  "A clear at a fractional scale" should "leave a device pixel it shares with a smoothed edge, and say which rows hold it" in {
    val (rows, split) = clearedRows(List(above))
    rows shouldBe List((27.0, 50.0))
    split shouldBe List(PixelRect(0, 20, 40, 2))
  }

  it should "take every pixel it owns beside a row of text" in {
    clearedRows(Nil) shouldBe (List((26.0, 50.0)), Nil)
  }

  "A clear at a whole scale" should "be the areas themselves, and leave no pixel split" in {
    SplitPixelClear.areas(List(below), List(above), 2.0, 2.0) shouldBe (List((0.0, 21.0, 40.0, 19.0)), Nil)
  }
