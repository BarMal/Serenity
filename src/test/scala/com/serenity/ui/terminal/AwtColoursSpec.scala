package com.serenity.ui.terminal

import java.awt.Color

import com.serenity.ui.color.RenderColor
import com.serenity.ui.terminal.AwtColours.toAwt
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** The Swing calls that still take a `java.awt.Color` get the render colour's every channel, alpha included, since a
  * zero-alpha background is the "show the backdrop through" sentinel (#1240).
  */
class AwtColoursSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  private val anyArgb = Gen.choose(Int.MinValue, Int.MaxValue)

  "AwtColours" should "round-trip every ARGB value through java.awt.Color unchanged" in
    forAll(anyArgb) { argb =>
      val awt = RenderColor.fromArgb(argb).toAwt
      awt.getRGB shouldBe argb
      AwtColours.fromAwt(awt).argb shouldBe argb
    }

  it should "keep every channel of an AWT colour, alpha included" in
    forAll(Gen.choose(0, 255), Gen.choose(0, 255), Gen.choose(0, 255), Gen.choose(0, 255)) { (r, g, b, a) =>
      val color = AwtColours.fromAwt(new Color(r, g, b, a))
      (color.red, color.green, color.blue, color.alpha) shouldBe (r, g, b, a)
      color.toAwt shouldBe new Color(r, g, b, a)
    }

  it should "tell transparent black from opaque black" in {
    AwtColours.fromAwt(new Color(0, 0, 0, 0)) should not be AwtColours.fromAwt(Color.BLACK)
  }
