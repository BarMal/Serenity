package com.serenity.ui.fonts

import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A surface's cells are the code font's. Text in another font is laid out by its own letters, however evenly spaced
  * they are, or it would be placed by one font's cells and painted on another's.
  */
class CodeFontGridSpec extends AnyFlatSpec with Matchers:

  private val Typewriter = "Courier Prime"

  private def laidOutByItsOwnLetters(font: FontSpec): Boolean =
    TestMeasure.wrapCache().layoutMemos.measurer.exists(_.measuresProportionally(font))

  private def typewriter(size: Float): FontConfig =
    FontConfig(
      textFontFamily = Typewriter,
      uiFontFamily = Typewriter,
      textFontSize = size,
      uiFontSize = size,
      textLigatures = false
    )

  "A fixed-width text or UI font" should "be laid out by its own letters at every size, ligatures or not" in
    List(10f, 11f, 12f, 15f, 20f).foreach { size =>
      withClue(s"$size pt: ") {
        laidOutByItsOwnLetters(FontLoader.previewTextSpec(typewriter(size))) shouldBe true
        laidOutByItsOwnLetters(FontLoader.previewUiSpec(typewriter(size))) shouldBe true
      }
    }

  "The code font" should "stay on its grid" in {
    val config = FontConfig(codeFontFamily = Typewriter, fontSize = 15f, enableLigatures = false)
    laidOutByItsOwnLetters(FontLoader.previewCodeSpec(config)) shouldBe false
  }

  it should "stay on its grid as the text font too" in {
    val config = typewriter(15f).copy(codeFontFamily = Typewriter, fontSize = 15f, enableLigatures = false)
    FontLoader.previewTextSpec(config) shouldBe FontLoader.previewCodeSpec(config)
    laidOutByItsOwnLetters(FontLoader.previewTextSpec(config)) shouldBe false
  }
