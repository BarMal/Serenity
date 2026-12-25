package com.serenity.testkit

import java.awt.Font

import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The specs tests build without AWT are the very values they used to read from AWT fonts (#2660): a test that moves
  * off `AwtFonts.spec(new Font(…))` hands the renderer and layout the same input it did.
  */
final class TestFontSpecsSpec extends AnyFlatSpec with Matchers:

  private val Families = List(Font.MONOSPACED, Font.SERIF, Font.SANS_SERIF, Font.DIALOG)

  private val Styles =
    List(
      (Font.PLAIN, false, false),
      (Font.BOLD, true, false),
      (Font.ITALIC, false, true),
      (Font.BOLD | Font.ITALIC, true, true)
    )

  "A logical spec" should "be what AWT reads from a font of that logical family, style and whole size" in {
    for
      family                <- Families
      (style, bold, italic) <- Styles
      size                  <- List(9, 12, 14, 20)
    do
      withClue(s"$family style $style size $size: ")(
        TestFontSpecs.logical(family, size.toFloat, bold, italic) shouldBe AwtFonts.spec(new Font(family, style, size))
      )
  }

  it should "be what AWT reads from a logical font derived to a fractional size" in {
    TestFontSpecs.logical("Monospaced", 13.5f) shouldBe
      AwtFonts.spec(new Font(Font.MONOSPACED, Font.PLAIN, 12).deriveFont(13.5f))
  }

  it should "carry no text attributes" in {
    val spec: FontSpec = TestFontSpecs.logical("Serif", 12f)
    (spec.ligatures, spec.strikethrough) shouldBe (false, false)
  }
