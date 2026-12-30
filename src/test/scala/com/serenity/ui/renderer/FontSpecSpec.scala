package com.serenity.ui.renderer

import com.serenity.testkit.{BundledFontSpecs, TestFonts}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class FontSpecSpec extends AnyFlatSpec with Matchers:

  "A FontSpec" should "be equal to another with the same data" in {
    val first  = TestFonts.serif(14f)
    val second = TestFonts.serif(14f).atSize(14.0f)
    first shouldBe second
    first.hashCode shouldBe second.hashCode
    val fromData = FontSpec(first.family, first.faceName, first.sizePt, false, false, false, false)
    fromData shouldBe first
  }

  it should "differ when the face, size, style or an attribute differs" in {
    val base = TestFonts.serif(14f)
    base should not be TestFonts.serif(15f)
    base should not be TestFonts.serif(14f, bold = true)
    base should not be TestFonts.serif(14f, italic = true)
    base should not be TestFonts.monospaced(14f)
  }

  it should "tell two faces of one family apart by their face names" in {
    val regular = BundledFontSpecs.courierPrime(14f)
    val bold    = BundledFontSpecs.courierPrimeBold(14f)
    regular.family shouldBe bold.family
    regular should not be bold
  }

  "A FontSpec's layout attributes" should "be carried exactly when it sets ligatures or strikethrough" in {
    val plain = FontSpec("Serif", "Serif", 14f, bold = false, italic = false, ligatures = false, strikethrough = false)
    List(
      plain                                              -> false,
      plain.copy(ligatures = true)                       -> true,
      plain.copy(strikethrough = true)                   -> true,
      plain.copy(ligatures = true, strikethrough = true) -> true,
      plain.copy(bold = true, italic = true)             -> false
    ).foreach((spec, carries) => withClue(s"$spec: ")(spec.carriesLayoutAttributes shouldBe carries))
  }
