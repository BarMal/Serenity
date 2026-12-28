package com.serenity.ui.layout

import com.serenity.testkit.{TestFontSpecs, TestFonts, TestMeasure}
import com.serenity.ui.layout.TextCaretMeasurement.{ColumnFontRun, LineFontResolver}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MeasurementMemoizationSpec extends AnyFlatSpec with Matchers:

  "MeasurementMemo" should "measure each key once and bound its size" in {
    val memo = MeasurementMemo[Int, Int](maxEntries = 2)(_ * 2)
    (1 to 3).foreach(memo(_))
    memo.measurements shouldBe 3L
    memo(3) shouldBe 6
    memo(3) shouldBe 6
    memo.measurements shouldBe 3L
  }

  "LineFontResolver.lineMetrics" should "probe each font once however many rows ask" in {
    val base   = TestFontSpecs.logical("Monospaced", 37f)
    val bigger = TestFonts.monospaced(41f, bold = true)
    val resolver = LineFontResolver(
      base,
      Vector(ColumnFontRun(0, 5, bigger), ColumnFontRun(5, 9, base))
    )
    val extents = FontLineExtents(TestMeasure.measurer.cellMetrics)

    val rows = Vector.fill(50)(resolver.lineMetrics(extents, 0, 9))

    extents.measurements shouldBe 2L
    rows.distinct.size shouldBe 1
  }

  it should "report the ceiling of the font's ascent over the ceiling of its descent and leading, as Skia gives them" in {
    val font                                   = TestFonts.serif(23f)
    val (skiaAscent, skiaDescent, skiaLeading) = TestMeasure.skiaMetrics(font)
    val metrics = LineFontResolver(font, Vector.empty)
      .lineMetrics(FontLineExtents(TestMeasure.measurer.cellMetrics), 0, 4)
    val ascent  = math.ceil(-skiaAscent.toDouble).toInt
    val descent = math.ceil((skiaDescent + skiaLeading).toDouble).toInt
    metrics shouldBe (ascent + descent, ascent)
  }

  it should "measure afresh at another render scale, which is another size of the font" in {
    val font    = TestFonts.monospaced(29f)
    val scaled  = font.atSize(2.0f * font.sizePt)
    val extents = FontLineExtents(TestMeasure.measurer.cellMetrics)
    LineFontResolver(font, Vector.empty).lineMetrics(extents, 0, 4)
    LineFontResolver(scaled, Vector.empty).lineMetrics(extents, 0, 4)
    LineFontResolver(scaled, Vector.empty).lineMetrics(extents, 0, 4)
    extents.measurements shouldBe 2L
  }

  "DropCapWidths" should "measure a glyph once per font and render context" in {
    val font     = TestFontSpecs.logical("Serif", 53f, bold = true)
    val measured = DropCapWidths(TestMeasure.measurer.glyphWidthPx)
    val widths   = Vector.fill(20)(measured(font, "W"))
    measured.measurements shouldBe 1L
    widths.distinct shouldBe Vector(TestMeasure.faces.faceFor(font).font.measureTextWidth("W"))
  }

  it should "stay zero for an empty glyph without measuring" in {
    val font     = TestFonts.serif(59f, bold = true)
    val measured = DropCapWidths(TestMeasure.measurer.glyphWidthPx)
    measured(font, "") shouldBe 0.0f
    measured.measurements shouldBe 0L
  }
