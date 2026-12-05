package com.serenity.ui.theme

import java.awt.Font
import java.nio.file.Paths

import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontDerivation, FontLoader}
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #2360: bold text in a bundled code font is drawn with the font's own Bold face, whose advances are the regular's,
  * not with a synthetic bold, which is about 5% wider and so drifts off a cell grid. A font that is not bundled keeps
  * its family and is set bold. Read here from the specs the derivation gives and the Skia fonts they draw as.
  */
class TextStyleBoldFaceSpec extends AnyFlatSpec with Matchers:

  private val sizes = Vector(8.0f, 12.0f, 14.0f, 20.0f, 22.0f)

  private def advances(spec: FontSpec): Vector[Float] =
    val font = TestMeasure.faces.faceFor(spec).font
    (0x20 to 0x7e).map(char => font.getWidths(font.getStringGlyphs(char.toChar.toString)).head).toVector

  private def resource(name: String): Font =
    Font.createFont(Font.TRUETYPE_FONT, Paths.get(getClass.getResource(s"/fonts/$name").toURI).toFile)

  private def bundledCode(size: Float, ligatures: Boolean = false): FontSpec =
    AwtFonts.spec(FontLoader.previewCodeFont(FontConfig(fontSize = size, enableLigatures = ligatures)))

  private def drawnSynthetically(spec: FontSpec): Boolean = TestMeasure.faces.faceFor(spec).font.isEmboldened

  "A bold style on the bundled code font" should "draw bold with the Bold face" in
    sizes.foreach { size =>
      val bold = FontDerivation.styled(bundledCode(size), TextStyle.bold)
      bold.family shouldBe "Monaspace Neon"
      drawnSynthetically(bold) shouldBe false
    }

  it should "report the font as bold, so the fallback chain draws bold too" in {
    FontDerivation.styled(bundledCode(14.0f), TextStyle.bold).isBold shouldBe true
    FontDerivation.styled(bundledCode(14.0f), TextStyle.boldItalic).isBold shouldBe true
  }

  it should "give bold every advance the regular face has" in
    sizes.foreach { size =>
      val base = bundledCode(size)
      withClue(s"$size px: ") {
        advances(FontDerivation.styled(base, TextStyle.bold)) shouldBe advances(
          FontDerivation.styled(base, TextStyle.normal)
        )
      }
    }

  it should "draw bold italic with the Bold face too, at the regular advances" in
    sizes.foreach { size =>
      val base = bundledCode(size)
      val font = FontDerivation.styled(base, TextStyle.boldItalic)
      withClue(s"$size px: ") {
        font.family shouldBe "Monaspace Neon"
        font.isItalic shouldBe true
        advances(font) shouldBe advances(FontDerivation.styled(base, TextStyle.normal))
      }
    }

  it should "keep italic, regular and underlined text as they were" in {
    val base = bundledCode(14.0f)
    FontDerivation.styled(base, TextStyle.normal).family shouldBe base.family
    FontDerivation.styled(base, TextStyle.italic).isItalic shouldBe true
    FontDerivation.styled(base, TextStyle.underlined).family shouldBe base.family
  }

  it should "keep the size a style asks for, the ligature setting and strikethrough" in {
    val withLigatures = bundledCode(14.0f, ligatures = true)
    val sized         = FontDerivation.styled(withLigatures, TextStyle(isBold = true, fontSize = Some(18.0f)))
    sized.sizePt shouldBe 18.0f
    sized.ligatures shouldBe true
    FontDerivation.styled(bundledCode(14.0f), TextStyle.bold).ligatures shouldBe false
    FontDerivation.styled(withLigatures, TextStyle(isBold = true, isStrikethrough = true)).strikethrough shouldBe true
  }

  "A bold style on Courier Prime, bundled for manuscripts and used as a test font" should "draw bold with its Bold face" in {
    val base = AwtFonts.spec(resource("CourierPrime-Regular.ttf").deriveFont(Font.PLAIN, 22.0f))
    val bold = FontDerivation.styled(base, TextStyle.bold)
    bold.family shouldBe "Courier Prime"
    drawnSynthetically(bold) shouldBe false
    advances(bold) shouldBe advances(base)
  }

  "A bold style on a font that is not bundled" should "set that family bold" in {
    val base = AwtFonts.spec(resource("SerenityProseTest.ttf").deriveFont(Font.PLAIN, 14.0f))
    val bold = FontDerivation.styled(base, TextStyle.bold)
    (bold.sizePt, bold.isBold) shouldBe (14.0f, true)
    val named = AwtFonts.spec(Font(Font.SERIF, Font.PLAIN, 14))
    FontDerivation.styled(named, TextStyle.bold).family shouldBe named.family
  }
