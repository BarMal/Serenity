package com.serenity.ui.fonts

import com.serenity.ui.skia.TestBundledTypefaces
import org.jetbrains.skia.{Font as SkFont, Typeface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1866 PR B: the bundled monochrome emoji family has a real Regular and a real Bold face. A variable font's weight
  * axis cannot be selected the way a face can, so a bold request has to find a face of its own; synthetic emboldening
  * would also widen the advance. The faces are read from the files the bundle carries: nothing registers them with AWT
  * (#2660), and Skia draws them by name from the bundle.
  */
class NotoEmojiFontSpec extends AnyFlatSpec with Matchers:

  private val grin   = Character.toString(0x1f600)
  private val sizePx = 40.0f

  private def family: String =
    FontLoader.emojiFontFamily.getOrElse(fail("the bundle does not carry the emoji font"))

  private def typeface(bold: Boolean): Typeface =
    val resource = if bold then "/fonts/NotoEmoji-Bold.ttf" else "/fonts/NotoEmoji-Regular.ttf"
    TestBundledTypefaces.load(resource).getOrElse(fail(s"Skia cannot read $resource"))

  private def skiaFont(bold: Boolean): SkFont = new SkFont(typeface(bold), sizePx)

  "The bundled emoji font" should "be one family with a Regular and a Bold face" in {
    typeface(bold = false).getFamilyName shouldBe family
    typeface(bold = false).isBold shouldBe false
    typeface(bold = true).isBold shouldBe true
    typeface(bold = true).getFamilyName shouldBe family
  }

  it should "cover emoji and the dingbat sparkle" in {
    typeface(bold = false).getUTF32Glyph(0x1f600) should not be 0
    typeface(bold = false).getUTF32Glyph(0x2728) should not be 0
  }

  it should "keep the advance when it is bold, because bold is its own face and not synthetic emboldening" in {
    skiaFont(bold = true).measureTextWidth(grin) shouldBe skiaFont(bold = false).measureTextWidth(grin) +- 0.001f
  }

  it should "draw a heavier glyph when it is bold" in {
    def inkArea(bold: Boolean): Float =
      val bounds = skiaFont(bold).measureText(grin, null)
      bounds.getWidth * bounds.getHeight
    inkArea(bold = true) should be > inkArea(bold = false)
  }
