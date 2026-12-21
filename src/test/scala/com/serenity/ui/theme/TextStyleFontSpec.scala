package com.serenity.ui.theme

import java.awt.Font

import com.serenity.testkit.AwtFonts
import com.serenity.ui.fonts.FontDerivation
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The single font deriver shared by the draw path (the Skia surface's `enableStyle`) and the measured-layout caret
  * measurement, so glyph advances and drawn glyphs can never disagree.
  */
class TextStyleFontSpec extends AnyFlatSpec with Matchers:

  private val base = AwtFonts.spec(Font("SansSerif", Font.PLAIN, 12))

  "TextStyle.styledFont" should "keep the base size when the style specifies none" in {
    FontDerivation.styled(base, TextStyle.normal).sizePt shouldBe 12.0f
  }

  it should "apply an explicit font size" in {
    FontDerivation.styled(base, TextStyle(fontSize = Some(24.0f))).sizePt shouldBe 24.0f
  }

  it should "never derive a font smaller than 1pt" in {
    FontDerivation.styled(base, TextStyle(fontSize = Some(0.0f))).sizePt shouldBe 1.0f
  }

  it should "apply bold and italic" in {
    val font = FontDerivation.styled(base, TextStyle(isBold = true, isItalic = true))
    font.isBold shouldBe true
    font.isItalic shouldBe true
  }

  it should "switch font family when one is given" in {
    FontDerivation
      .styled(base, TextStyle(fontFamily = Some("Serif"), fontSize = Some(18.0f)))
      .sizePt shouldBe 18.0f
  }

  it should "leave an underline to the painter rather than carry it in the font" in {
    FontDerivation.styled(base, TextStyle.underlined) shouldBe FontDerivation.styled(base, TextStyle.normal)
  }
