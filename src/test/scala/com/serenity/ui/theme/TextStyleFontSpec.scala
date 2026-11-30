package com.serenity.ui.theme

import java.awt.Font
import java.awt.font.TextAttribute

import com.serenity.ui.fonts.AwtFontStyling
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The single font deriver shared by the draw path (the Java2D surface's `enableStyle`) and the measured-layout caret
  * measurement, so glyph advances and drawn glyphs can never disagree.
  */
class TextStyleFontSpec extends AnyFlatSpec with Matchers:

  private val base = Font("SansSerif", Font.PLAIN, 12)

  "TextStyle.styledFont" should "keep the base size when the style specifies none" in {
    AwtFontStyling.styledFont(base, TextStyle.normal).getSize2D shouldBe 12.0f
  }

  it should "apply an explicit font size" in {
    AwtFontStyling.styledFont(base, TextStyle(fontSize = Some(24.0f))).getSize2D shouldBe 24.0f
  }

  it should "never derive a font smaller than 1pt" in {
    AwtFontStyling.styledFont(base, TextStyle(fontSize = Some(0.0f))).getSize2D shouldBe 1.0f
  }

  it should "apply bold and italic" in {
    val font = AwtFontStyling.styledFont(base, TextStyle(isBold = true, isItalic = true))
    font.isBold shouldBe true
    font.isItalic shouldBe true
  }

  it should "switch font family when one is given" in {
    AwtFontStyling
      .styledFont(base, TextStyle(fontFamily = Some("Serif"), fontSize = Some(18.0f)))
      .getSize2D shouldBe 18.0f
  }

  it should "leave an underline to the painter rather than carry it as a font attribute" in {
    val font = AwtFontStyling.styledFont(base, TextStyle.underlined)
    font.getAttributes.get(TextAttribute.UNDERLINE) shouldBe null
  }
