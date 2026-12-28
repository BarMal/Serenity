package com.serenity.ui.skia

import org.jetbrains.skia.{FontVariation, Typeface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FaceSlantSpec extends AnyFlatSpec with Matchers:

  private def bundled(family: String, italic: Boolean = false): Typeface =
    BundledFaces.default.faceOf(family, bold = false, italic).getOrElse(fail(s"the bundled $family is missing"))

  private val variable = bundled("Monaspace Neon Var")

  /** What Windows says of any face that has an axis to slant on. */
  private def calledItalic(face: Typeface): Boolean = FaceSlant.of(reportsItalic = true, FaceSlant.positionsOf(face))

  "A variable face" should "be upright while it stands upright on its axis, whatever it calls itself" in {
    FaceSlant.positionsOf(variable) shouldBe List(0f)
    calledItalic(variable) shouldBe false
  }

  it should "still be upright in another weight" in {
    calledItalic(variable.makeClone(FontVariation("wght", 700f))) shouldBe false
  }

  it should "be slanted once it is moved along that axis" in {
    val slanted = variable.makeClone(FontVariation("slnt", -11f))
    FaceSlant.positionsOf(slanted) shouldBe List(-11f)
    FaceSlant.of(reportsItalic = false, FaceSlant.positionsOf(slanted)) shouldBe true
  }

  "A face with no axis to slant on" should "be what it calls itself" in {
    FaceSlant.of(bundled("Courier Prime", italic = true)) shouldBe true
    FaceSlant.of(bundled("Courier Prime")) shouldBe false
    calledItalic(bundled("Courier Prime")) shouldBe true
  }

  "Every bundled face" should "slant or not as the table of bundled fonts says" in
    BundledFaces.Fonts.foreach { font =>
      withClue(s"${font.resource}: ")(
        BundledFaces.readResource(font.resource).map(FaceSlant.of) shouldBe Some(font.italic)
      )
    }
