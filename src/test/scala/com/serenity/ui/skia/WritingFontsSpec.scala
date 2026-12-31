package com.serenity.ui.skia

import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.{BundledFamily, FontFamilyCatalog, FontLoader}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The families bundled for the reader to choose, which no preset sets. */
class WritingFontsSpec extends AnyFlatSpec with Matchers:

  private val prose = List("Literata", "Newsreader")
  private val code  = List("IBM Plex Mono", "JetBrains Mono")
  private val named = FontFamilyCatalog.machine(None)

  "Literata and Newsreader" should "be offered for prose and the UI, and not for code" in {
    named.text should contain allElementsOf prose
    named.ui should contain allElementsOf prose
    named.monospace should contain noElementsOf prose
  }

  "IBM Plex Mono and JetBrains Mono" should "be offered for code, after a fresh install's own, and for writing" in {
    named.monospace.take(3) shouldBe FontLoader.BundledCodeFontFamily :: code
    named.text should contain allElementsOf code
  }

  they should "draw every character one width, in every style" in
    code.foreach { family =>
      for bold <- List(false, true); italic <- List(false, true) do
        withClue(s"$family, bold $bold, italic $italic: ") {
          val face   = BundledFaces.default.faceOf(family, bold, italic).getOrElse(fail("not bundled"))
          val glyphs = face.getStringGlyphs("iMW0.@")
          face.getUnitsPerEm should be > 0
          glyphs.toList should not contain 0.toShort
        }
      TestMeasure.measurer.isMonospaced(FontLoader.logicalSpec(family, 13f)) shouldBe true
    }

  "Each of them" should "come in four faces of its own, whatever its files call themselves" in
    (prose ++ code).foreach { family =>
      val faces =
        for bold <- List(false, true); italic <- List(false, true)
        yield BundledFaces.default.faceOf(family, bold, italic)
      withClue(s"$family: ") {
        faces.flatten should have size 4
        faces.flatten.map(face => (face.isBold, FaceSlant.of(face))) shouldBe
          List((false, false), (false, true), (true, false), (true, true))
      }
      BundledFamily.ships(family) shouldBe true
    }

  "Newsreader" should "be found by the name in its files too" in {
    BundledFaces.default.faceOf("Newsreader 16pt", bold = true, italic = false) shouldBe
      BundledFaces.default.faceOf("Newsreader", bold = true, italic = false)
    FontFamilyCatalog.machine(None).text should not contain "Newsreader 16pt"
  }

  "The bundled choices" should "change no default" in {
    val fonts = FontLoader.FontConfig()
    List(fonts.codeFontFamily, fonts.textFontFamily, fonts.uiFontFamily) should contain noElementsOf (prose ++ code)
  }
