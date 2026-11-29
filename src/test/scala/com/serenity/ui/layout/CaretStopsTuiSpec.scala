package com.serenity.ui.layout

import java.awt.font.TextAttribute

import com.serenity.testkit.TestMeasure
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The terminal's carets are cells, so a kerned font must not move them: only the measured, pixel layout follows
  * glyphs.
  */
class CaretStopsTuiSpec extends AnyFlatSpec with Matchers:

  private val frc = com.serenity.testkit.TestMeasure.awtFontRenderContext
  private val kernedInter =
    BundledInterFont.plain(14f).deriveFont(java.util.Map.of(TextAttribute.KERNING, TextAttribute.KERNING_ON))

  "A forced cell layout" should "place every caret stop on its cell, whatever the font kerns" in {
    val text = "AVAWAY To WWWW"
    val stops =
      TextLayoutSnapshot.caretXsForText(
        text,
        FontSpec.fromAwt(kernedInter),
        TestMeasure.layoutMemos(),
        Some(CellMetrics.cellUnit),
        forceCellLayout = true
      )

    stops shouldBe Vector.tabulate(text.length + 1)(_.toFloat)
  }
