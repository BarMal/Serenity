package com.serenity.ui.layout

import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The font-keyed measurements layout and painting share belong to the cache that wraps with them, not to the JVM: a
  * font probed for one owner is still unprobed for another.
  */
class LayoutMemosOwnershipSpec extends AnyFlatSpec with Matchers:

  private val font = TestFontSpecs.logical("Serif", 47f, bold = true)

  "A wrap cache's line extents" should "be probed once per owner" in {
    val (owner, other) = (TestMeasure.wrapCache(), TestMeasure.wrapCache())

    Vector.fill(10)(owner.layoutMemos.lineExtents.of(font))

    owner.layoutMemos.lineExtents.measurements shouldBe 1L
    other.layoutMemos.lineExtents.measurements shouldBe 0L
  }

  "A wrap cache's drop cap glyph widths" should "be measured once per owner" in {
    val (owner, other) = (TestMeasure.wrapCache(), TestMeasure.wrapCache())

    Vector.fill(10)(owner.layoutMemos.dropCapWidths(font, "W"))

    owner.layoutMemos.dropCapWidths.measurements shouldBe 1L
    other.layoutMemos.dropCapWidths.measurements shouldBe 0L
  }

  "A wrap cache that is not remembering" should "keep nothing between asks" in {
    WrappedLineCache.Uncached.layoutMemos.lineExtents.of(font)

    WrappedLineCache.Uncached.layoutMemos.lineExtents.measurements shouldBe 0L
  }

  "Exact measurements" should "be counted by the layout memos they were measured for, not by the thread" in {
    val kerned         = TestFontSpecs.logical("Serif", 15f)
    val (owner, other) = (TestMeasure.layoutMemos(), TestMeasure.layoutMemos())

    ExactCaretXs.layoutCaretXs(
      "Tales of AVAST waves",
      0,
      TextCaretMeasurement.singleFontResolver(kerned),
      MeasuredBy(TestMeasure.measurer, owner)
    )

    owner.exactMeasurements shouldBe 1L
    other.exactMeasurements shouldBe 0L
  }
