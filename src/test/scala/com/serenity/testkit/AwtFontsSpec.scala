package com.serenity.testkit

import java.awt.Font
import java.awt.font.TextAttribute

import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class AwtFontsSpec extends AnyFlatSpec with Matchers:

  private def attributed(font: Font, attribute: TextAttribute, value: AnyRef): Font =
    font.deriveFont(java.util.Map.of(attribute, value))

  "AwtFonts.spec" should "read the family, size and style of a plain font" in {
    val spec = AwtFonts.spec(new Font(Font.SERIF, Font.PLAIN, 14))
    spec.family shouldBe new Font(Font.SERIF, Font.PLAIN, 14).getFamily
    spec.sizePt shouldBe 14.0f
    spec.isBold shouldBe false
    spec.isItalic shouldBe false
    spec.ligatures shouldBe false
    spec.strikethrough shouldBe false
  }

  it should "read bold and italic from the style" in {
    val spec = AwtFonts.spec(new Font(Font.SERIF, Font.BOLD | Font.ITALIC, 12))
    spec.isBold shouldBe true
    spec.isItalic shouldBe true
  }

  it should "read the ligature and strikethrough attributes" in {
    val base      = new Font(Font.SERIF, Font.PLAIN, 14)
    val ligatured = attributed(base, TextAttribute.LIGATURES, TextAttribute.LIGATURES_ON)
    val struck    = attributed(base, TextAttribute.STRIKETHROUGH, TextAttribute.STRIKETHROUGH_ON)
    AwtFonts.spec(ligatured).ligatures shouldBe true
    AwtFonts.spec(ligatured).strikethrough shouldBe false
    AwtFonts.spec(struck).strikethrough shouldBe true
    AwtFonts.spec(struck).ligatures shouldBe false
  }

  it should "keep a fractional size" in {
    AwtFonts.spec(new Font(Font.SERIF, Font.PLAIN, 14).deriveFont(13.5f)).sizePt shouldBe 13.5f
  }

  "AwtFonts.font" should "hand back the AWT font the spec was read from" in {
    val font = new Font(Font.SERIF, Font.BOLD, 14)
    AwtFonts.font(AwtFonts.spec(font)) should be theSameInstanceAs font
  }

  it should "build an equivalent AWT font for a spec made from data" in {
    val source = attributed(
      attributed(
        new Font(Font.SERIF, Font.BOLD | Font.ITALIC, 14).deriveFont(13.5f),
        TextAttribute.LIGATURES,
        TextAttribute.LIGATURES_ON
      ),
      TextAttribute.STRIKETHROUGH,
      TextAttribute.STRIKETHROUGH_ON
    )
    val read = AwtFonts.spec(source)
    val built = FontSpec(
      read.family,
      read.faceName,
      read.sizePt,
      read.isBold,
      read.isItalic,
      read.ligatures,
      read.strikethrough
    )()
    val awt = AwtFonts.font(built)
    awt.getFamily shouldBe source.getFamily
    awt.getSize2D shouldBe 13.5f
    awt.isBold shouldBe true
    awt.isItalic shouldBe true
    awt.getAttributes.get(TextAttribute.LIGATURES) shouldBe TextAttribute.LIGATURES_ON
    awt.getAttributes.get(TextAttribute.STRIKETHROUGH) shouldBe TextAttribute.STRIKETHROUGH_ON
    AwtFonts.spec(awt) shouldBe read
  }

  it should "give the spec it already read for the same font instance, and read another instance afresh" in {
    val font  = new Font(Font.SERIF, Font.PLAIN, 14)
    val first = AwtFonts.spec(font)
    (AwtFonts.spec(font) eq first) shouldBe true

    val other = new Font(Font.SERIF, Font.PLAIN, 14)
    val read  = AwtFonts.spec(other)
    (read eq first) shouldBe false
    read shouldBe first
    AwtFonts.font(read) should be theSameInstanceAs other
  }

  it should "give back the spec a font was built from, for a family AWT does not list as well as for one it does" in
    List("NotInstalledAnywhere", Font.SERIF).foreach { family =>
      val built =
        FontSpec(family, family, 17.5f, bold = true, italic = false, ligatures = false, strikethrough = true)()

      AwtFonts.spec(AwtFonts.font(built)) shouldBe built
      AwtFonts.spec(AwtFonts.font(built)).family shouldBe family
    }
