package com.serenity.ui.skia

import com.serenity.config.WrapColumn
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.{FontFamilyCatalog, FontLoader}
import com.serenity.ui.presets.UiPreset
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Writing preset sets prose in a serif the application ships, so its column is the same width on every machine. */
class WritingPresetFontSpec extends AnyFlatSpec with Matchers:

  private val writing = UiPreset.builtIns.find(_.name == "Writing").map(_.config).getOrElse(fail("no Writing"))
  private val fonts   = writing.editorConfig.fontConfig

  "The Writing preset" should "set prose in the bundled serif, in every style" in {
    fonts.textFontFamily shouldBe "Noto Serif"
    List((false, false), (true, false), (false, true), (true, true)).foreach { (bold, italic) =>
      val face = SkiaTypefaces.typefaceFor(SkiaTypefaces.TypefaceKey(fonts.textFontFamily, bold, italic))
      withClue(s"bold=$bold italic=$italic, resolved ${face.getFamilyName}: ") {
        SkiaTypefaces.bundledTypefaces.exists(_ eq face) shouldBe true
        (face.isBold, face.isItalic) shouldBe (bold, italic)
      }
    }
  }

  it should "give a column between 560 and 640 pixels wide" in {
    val measure = writing.surfaceConfig.wrapColumn match
      case WrapColumn.Ch(count) => count
      case other                => fail(s"expected a count of characters, got $other")

    val columnPx = measure * TestMeasure.measurer.glyphWidthPx(FontLoader.previewTextSpec(fonts), "0")

    columnPx.toDouble should (be >= 560.0 and be <= 640.0)
  }

  "Every bundled family offered for prose" should "be in the window's and the terminal's font lists" in
    List("Noto Sans", "Noto Serif", "Courier Prime").foreach { family =>
      withClue(s"$family: ") {
        SkiaFontCatalogue.catalogue.text should contain(family)
        SkiaFontCatalogue.catalogue.ui should contain(family)
        FontFamilyCatalog.system.text should contain(family)
      }
    }
