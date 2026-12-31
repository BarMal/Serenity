package com.serenity.ui.layout

import java.util.concurrent.atomic.AtomicReference

import com.serenity.testkit.TestFontSpecs
import com.serenity.text.AllocationProbe
import com.serenity.ui.layout.TextCaretMeasurement.{ColumnFontRun, LineFontResolver}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every line a layout measures gets a resolver, so what one costs is paid for each line of every pane laid out. */
class LineResolverAllocationSpec extends AnyFlatSpec with Matchers:

  private val font   = TestFontSpecs.logical("Serif", 14f)
  private val styled = LineFontResolver(font, Vector(ColumnFontRun(0, 5, font), ColumnFontRun(5, 9, font)), tabSize = 4)
  private val sink   = AtomicReference[AnyRef]()

  "A line with no font runs" should "cost its resolver and nothing to look its runs up with" in
    AllocationProbe
      .allocatedBytes(sink.set(LineFontResolver(font, Vector.empty)))
      .foreach(_ should be <= 96L)

  "A line's resolver" should "be the same one when it is given the tab size it has" in {
    styled.withTabSize(4) should be theSameInstanceAs styled
  }

  it should "differ from the one it came from in nothing but a new tab size" in {
    styled.withTabSize(8) shouldBe LineFontResolver(font, styled.runs, tabSize = 8)
  }
