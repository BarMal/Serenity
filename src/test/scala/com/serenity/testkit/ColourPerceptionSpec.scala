package com.serenity.testkit

import com.serenity.testkit.ColourDifference.Lab
import com.serenity.ui.color.RenderColor
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ColourPerceptionSpec extends AnyFlatSpec with Matchers:

  "CIEDE2000" should "give the differences its authors published for their test pairs" in {
    // Sharma, Wu and Dalal (2005), table 1: pairs 1, 4, 7, 10, 17, 19, 20 and 25.
    val published = List(
      (Lab(50, 2.6772, -79.7751), Lab(50, 0, -82.7485), 2.0425),
      (Lab(50, -1.3802, -84.2814), Lab(50, 0, -82.7485), 1.0000),
      (Lab(50, 0, 0), Lab(50, -1, 2), 2.3669),
      (Lab(50, 2.49, -0.001), Lab(50, -2.49, 0.0010), 7.1792),
      (Lab(50, 2.5, 0), Lab(73, 25, -18), 27.1492),
      (Lab(50, 2.5, 0), Lab(56, -27, -3), 31.9030),
      (Lab(50, 2.5, 0), Lab(58, 24, 15), 19.4535),
      (Lab(60.2574, -34.0099, 36.2677), Lab(60.4626, -34.1751, 39.4387), 1.2644)
    )
    published.foreach { (first, second, difference) =>
      ColourDifference.ciede2000(first, second) shouldBe difference +- 0.0001
      ColourDifference.ciede2000(second, first) shouldBe difference +- 0.0001
    }
  }

  it should "put black and white a hundred apart" in {
    ColourDifference.between(RenderColor.Black, RenderColor.White) shouldBe 100.0 +- 0.01
  }

  "Every kind of colour vision" should "see greys as they are" in
    ColourVision.values.foreach { vision =>
      List(0x00, 0x40, 0x80, 0xff).foreach { level =>
        val seen = vision.seen(RenderColor.fromRgba(level, level, level))
        List(seen.red, seen.green, seen.blue).foreach(_ shouldBe level +- 1)
      }
    }

  "Missing the long-wave or medium-wave cones" should "bring a red and a green of one lightness together" in {
    val (red, green) = (RenderColor.fromArgb(0xffb85c50), RenderColor.fromArgb(0xff5c8a3c))
    val inFull       = ColourDifference.between(red, green)
    List(ColourVision.Protanopia, ColourVision.Deuteranopia).foreach { vision =>
      ColourDifference.between(vision.seen(red), vision.seen(green)) should be < inFull / 2
    }
  }
