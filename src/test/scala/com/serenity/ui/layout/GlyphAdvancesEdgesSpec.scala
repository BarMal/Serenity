package com.serenity.ui.layout

import java.awt.Font
import java.awt.font.TextAttribute

import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.layout.TextCaretMeasurement.singleFontResolver
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A row that stops after a character does not feel the kerning its successor would pull, so its trailing edge there is
  * that character's caret less the kerning; the edges are read from carets the caller already summed (#2445), not
  * summed again.
  */
class GlyphAdvancesEdgesSpec extends AnyFlatSpec with Matchers:

  private val kerned =
    Font(Font.SERIF, Font.PLAIN, 14).deriveFont(java.util.Map.of(TextAttribute.KERNING, TextAttribute.KERNING_ON))

  private val text = "AVAVA To WAVY Yo, LT 'AV' Ta."

  private def advances: GlyphAdvances =
    GlyphAdvances.measure(text, 0, text.length, 0, singleFontResolver(AwtFonts.spec(kerned)), TestMeasure.measurer)

  "The trailing edges of a row" should "be its carets, less the kerning each character's successor pulls" in {
    val measured = advances
    List((0, text.length), (3, 9), (10, 1), (7, 0)).foreach { (from, count) =>
      val carets   = measured.caretsFrom(from, count)
      val kernings = measured.kerningsFrom(from, count)
      val expected = (0 to count).map(index =>
        if index > 0 && index < count then carets(index) - kernings(index - 1) else carets(index)
      )
      withClue(s"[$from, ${from + count}): ")(measured.trailingEdges(carets, from).toVector shouldBe expected.toVector)
    }
  }

  they should "differ from the carets somewhere in a kerned text, or the spec above would show nothing" in {
    val measured = advances
    val carets   = measured.caretsFrom(0, text.length)
    measured.trailingEdges(carets, 0).toVector should not be carets.toVector
  }
