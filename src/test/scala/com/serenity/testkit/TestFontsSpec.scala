package com.serenity.testkit

import java.awt.Font
import java.awt.font.TextAttribute

import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TestFontsSpec extends AnyFlatSpec with Matchers:

  private type Builder = (Float, Boolean, Boolean) => FontSpec

  private val families: List[(String, Builder)] = List(
    Font.MONOSPACED -> (TestFonts.monospaced(_, _, _)),
    Font.SERIF      -> (TestFonts.serif(_, _, _)),
    Font.SANS_SERIF -> (TestFonts.sansSerif(_, _, _))
  )

  private val styles = for bold <- List(false, true); italic <- List(false, true) yield (bold, italic)
  private val sizes  = List(8.0f, 12.0f, 13.5f, 14.0f, 36.0f)

  /** AWT's reading with the face name it gives a logical family set aside: that name is AWT's platform naming
    * ("Monospaced.plain" on Linux and Windows, "Monospaced" on macOS), and Skia resolves a logical family by family and
    * style alone, so every field Skia reads is still compared.
    */
  private def readByAwt(font: Font, like: FontSpec): FontSpec = AwtFonts.spec(font).copy(faceName = like.faceName)

  private def awt(family: String, size: Float, bold: Boolean, italic: Boolean): Font =
    val style = (if bold then Font.BOLD else 0) | (if italic then Font.ITALIC else 0)
    new Font(family, style, size.toInt).deriveFont(size)

  families.foreach { (family, build) =>
    s"The $family test font" should "be the spec read from AWT's font, in every style and size" in
      (for (bold, italic) <- styles; size <- sizes yield (bold, italic, size)).foreach { (bold, italic, size) =>
        withClue(s"bold=$bold italic=$italic size=$size: ") {
          build(size, bold, italic) shouldBe readByAwt(awt(family, size, bold, italic), build(size, bold, italic))
        }
      }

    it should "still be it with ligatures or strikethrough on" in {
      val font   = awt(family, 14.0f, bold = false, italic = false)
      val joined = font.deriveFont(java.util.Map.of(TextAttribute.LIGATURES, TextAttribute.LIGATURES_ON))
      val struck = font.deriveFont(java.util.Map.of(TextAttribute.STRIKETHROUGH, TextAttribute.STRIKETHROUGH_ON))

      build(14.0f, false, false).copy(ligatures = true) shouldBe readByAwt(joined, build(14.0f, false, false))
      build(14.0f, false, false).copy(strikethrough = true) shouldBe readByAwt(struck, build(14.0f, false, false))
    }

    it should "be measured as AWT's font is" in {
      val font = awt(family, 14.0f, bold = true, italic = false)
      val spec = build(14.0f, true, false)

      TestMeasure.cellMetrics(spec) shouldBe TestMeasure.cellMetrics(font)
      TestMeasure.glyphAdvancePx(spec) shouldBe TestMeasure.glyphAdvancePx(font)
      TestMeasure.skiaInk(spec, "Wig") shouldBe TestMeasure.skiaInk(font, "Wig")
    }
  }
