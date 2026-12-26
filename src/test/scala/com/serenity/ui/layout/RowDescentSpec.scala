package com.serenity.ui.layout

import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.TextCaretMeasurement.{ColumnFontRun, LineFontResolver}
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RowDescentSpec extends AnyFlatSpec with Matchers:

  // Off-grid sizes keep these fonts distinct from the ones the other specs probe.
  private def font(family: String, size: Float, bold: Boolean = false, italic: Boolean = false): FontSpec =
    TestFontSpecs.logical(family, size + 0.25f, bold, italic)

  private val extents = FontLineExtents(TestMeasure.measurer.cellMetrics)

  private val heading = font("Serif", 28f, bold = true)
  private val body    = font("Monospaced", 12f)

  private def rowOf(fonts: Vector[FontSpec]): (Int, Int) =
    val runs = fonts.zipWithIndex.map((f, index) => ColumnFontRun(index * 10, index * 10 + 10, f))
    LineFontResolver(fonts.head, runs).lineMetrics(extents, 0, fonts.length * 10)

  private def assertRoomForDescenders(fonts: Vector[FontSpec]): Unit =
    val metrics              = fonts.map(TestMeasure.skiaMetrics)
    val maxAscent            = metrics.map((ascent, _, _) => -ascent).max
    val maxDescent           = metrics.map((_, descent, _) => descent).max
    val (heightPx, ascentPx) = rowOf(fonts)
    withClue(
      s"fonts=${fonts.map(f => s"${f.faceName}/${f.sizePt}")} height=$heightPx ascent=$ascentPx: "
    ) {
      (heightPx - ascentPx).toFloat should be >= maxDescent
      heightPx.toFloat should be >= maxAscent + maxDescent
    }

  "a row mixing a large bold heading run with body runs" should "leave room below the baseline for the deepest descent" in
    assertRoomForDescenders(Vector(heading, body))

  it should "leave room however the runs are ordered" in
    assertRoomForDescenders(Vector(body, heading, font("SansSerif", 14f, italic = true)))

  "a row of a single font" should "leave room below the baseline for its descent at every size" in {
    for
      family <- List("Serif", "SansSerif", "Monospaced")
      bold   <- List(false, true)
      size   <- (8 to 40).map(_.toFloat)
    do assertRoomForDescenders(Vector(font(family, size, bold)))
  }

  "a row of mixed fonts" should "leave room below the baseline for the deepest descent at every size pair" in {
    val sizes = List(10f, 12f, 14f, 16f, 21f, 28f)
    for
      first  <- sizes.flatMap(size => List(font("Serif", size, bold = true), font("SansSerif", size)))
      second <- sizes.map(size => font("Monospaced", size))
    do assertRoomForDescenders(Vector(first, second))
  }
