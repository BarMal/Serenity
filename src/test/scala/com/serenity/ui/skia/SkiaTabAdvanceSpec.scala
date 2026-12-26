package com.serenity.ui.skia

import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.layout.TextMeasurer.LineFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A tab is as wide wherever it is drawn and however its row is measured (#3123). Skia's shaper sent a tab the base
  * font has no glyph for to a fallback font, wider, whenever a row held a character that sends it down a path other
  * than the Latin one, so the same tab drew wider beside a quotation mark than without it, and wider than layout
  * measured it.
  */
class SkiaTabAdvanceSpec extends AnyFlatSpec with Matchers:

  private val serif = AwtFonts.spec(new java.awt.Font(java.awt.Font.SERIF, java.awt.Font.PLAIN, 14))
  private val face  = TestMeasure.faces.faceFor(serif)
  private val fonts = LineFonts(serif, Vector.empty)

  // After "a\tb", a character for each path a stretch is shaped by: none (the Latin runs), a quotation mark (font
  // runs), a Greek letter (Skia's own line), a combining accent (Skia's own line) and a Hebrew letter (bidi runs).
  private val suffixes = List("", "\u2018", "\u03b1", "e\u0301", "\u05d0")
  private val texts    = suffixes.map(suffix => s"a\tb$suffix")

  private def painted(text: String): Float =
    new SkiaShapedTextCache()
      .stretchOf(text, face.shaping)
      .leftEdgeOf(2)
      .getOrElse(fail(s"no edge after the tab in $text"))

  private def laidOut(text: String): Float =
    TestMeasure.measurer.caretXs(text, 0, fonts, measuredLayout = true, TestMeasure.cellMetrics(serif))(2)

  "a tab's painted advance" should "be the same with and without a character elsewhere in the row that is not Latin" in {
    val plain = painted("a\tb")
    texts.map(text => text -> painted(text)).filterNot((_, x) => math.abs(x - plain) < 0.01f) shouldBe Nil
  }

  it should "be where layout puts the character after it, in every row" in {
    texts.map(text => (text, painted(text), laidOut(text))).filterNot((_, p, l) => math.abs(p - l) < 0.01f) shouldBe Nil
  }

  "the exact search" should "place the character after a tab where layout does" in {
    texts
      .map(text => (text, TestMeasure.measurer.exactCaretXs(text, 0, fonts)(2), laidOut(text)))
      .filterNot((_, exact, l) => math.abs(exact - l) < 0.01f) shouldBe Nil
  }
