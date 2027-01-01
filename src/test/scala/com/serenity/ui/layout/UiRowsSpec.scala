package com.serenity.ui.layout

import com.serenity.config.InterfaceDensity
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class UiRowsSpec extends AnyFlatSpec with Matchers:

  private def heights(sizePx: Float): List[Int] =
    val rows = UiRows(TestMeasure.layoutMemos())
    InterfaceDensity.values.toList.map(rows.heightPx(BundledFontSpecs.interSubset(sizePx), _, 17))

  "A row of the interface" should "be 17, 23 or 29 pixels tall at the default size, by density" in {
    InterfaceDensity.values.toList shouldBe
      List(InterfaceDensity.Compact, InterfaceDensity.Comfortable, InterfaceDensity.Spacious)
    heights(14.0f) shouldBe List(17, 23, 29)
  }

  it should "grow with the interface font, its padding with it" in {
    val List(compact, comfortable, spacious) = heights(28.0f): @unchecked
    (comfortable - compact) shouldBe 12
    (spacious - compact) shouldBe 24
  }

  "A row's baseline" should "stay where it is as the row grows, but for half of what it grew by" in {
    val rows = UiRows(TestMeasure.layoutMemos())
    val font = BundledFontSpecs.interSubset(14.0f)
    List(23, 29).map(rows.baselinePx(font, _, 11)) shouldBe List(17, 20)
  }

  it should "leave room for what hangs below the line" in {
    val rows = UiRows(TestMeasure.layoutMemos())
    val font = BundledFontSpecs.interSubset(14.0f)
    val ink  = TestMeasure.skiaInk(font, "gjpqy")
    (17 - rows.baselinePx(font, 17, 11)).toFloat should be >= ink.getBottom
  }

  it should "be the grid's own where nothing is measured" in {
    UiRows(LayoutMemos()).baselinePx(BundledFontSpecs.interSubset(14.0f), 17, 11) shouldBe 11
    InterfaceDensity.values.toList
      .map(UiRows(LayoutMemos()).heightPx(BundledFontSpecs.interSubset(14.0f), _, 1))
      .distinct shouldBe List(1)
  }
