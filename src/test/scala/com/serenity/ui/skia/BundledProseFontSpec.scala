package com.serenity.ui.skia

import com.serenity.session.given
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontFamilyCatalog, FontLoader}
import io.circe.parser.decode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Prose and the UI default to a sans-serif face the application ships, Noto Sans, so they look and wrap the same on
  * every machine rather than in whatever face the machine maps the logical `SansSerif` to (#2788).
  */
class BundledProseFontSpec extends AnyFlatSpec with Matchers:

  private val family = FontLoader.BundledProseFontFamily

  private def resolved(bold: Boolean, italic: Boolean) =
    SkiaTypefaces.typefaceFor(SkiaTypefaces.TypefaceKey(family, bold, italic))

  "The default prose and UI family" should "be the bundled Noto Sans" in {
    family shouldBe "Noto Sans"
    FontConfig().textFontFamily shouldBe family
    FontConfig().uiFontFamily shouldBe family
  }

  it should "be what a restored session that names no family falls back to" in {
    decode[FontConfig]("{}").map(config => (config.textFontFamily, config.uiFontFamily)) shouldBe Right(
      (family, family)
    )
  }

  it should "resolve to the bundled faces, whatever Noto Sans the machine has installed" in
    List((false, false), (true, false), (false, true), (true, true)).foreach { (bold, italic) =>
      val face = resolved(bold, italic)
      withClue(s"bold=$bold italic=$italic, resolved ${face.getFamilyName}: ") {
        SkiaTypefaces.bundledTypefaces.exists(_ eq face) shouldBe true
        face.isBold shouldBe bold
        face.isItalic shouldBe italic
      }
    }

  it should "be offered by the GUI's and the terminal's font lists, so it never reads as a missing font" in {
    SkiaFontCatalogue.catalogue.text should contain(family)
    SkiaFontCatalogue.catalogue.ui should contain(family)
    FontFamilyCatalog.system.text should contain(family)
    FontLoader.missingFamilies(FontConfig(), SkiaFontCatalogue.catalogue) shouldBe Nil
    FontLoader.missingFamilies(FontConfig(), FontFamilyCatalog.system) shouldBe Nil
  }
