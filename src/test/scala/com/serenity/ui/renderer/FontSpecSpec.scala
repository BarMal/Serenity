package com.serenity.ui.renderer

import java.awt.Font

import com.serenity.testkit.AwtFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class FontSpecSpec extends AnyFlatSpec with Matchers:

  private def bundled(resource: String): Font =
    val stream = getClass.getResourceAsStream(resource)
    try Font.createFont(Font.TRUETYPE_FONT, stream).deriveFont(14f)
    finally stream.close()

  "A FontSpec" should "be equal to another with the same data whichever AWT font it was read from" in {
    val first  = AwtFonts.spec(new Font(Font.SERIF, Font.PLAIN, 14))
    val second = AwtFonts.spec(new Font(Font.SERIF, Font.PLAIN, 14).deriveFont(14.0f))
    first shouldBe second
    first.hashCode shouldBe second.hashCode
    val fromData = FontSpec(first.family, first.faceName, first.sizePt, false, false, false, false)()
    fromData shouldBe first
  }

  it should "differ when the face, size, style or an attribute differs" in {
    val base = AwtFonts.spec(new Font(Font.SERIF, Font.PLAIN, 14))
    base should not be AwtFonts.spec(new Font(Font.SERIF, Font.PLAIN, 15))
    base should not be AwtFonts.spec(new Font(Font.SERIF, Font.BOLD, 14))
    base should not be AwtFonts.spec(new Font(Font.SERIF, Font.ITALIC, 14))
    base should not be AwtFonts.spec(new Font(Font.MONOSPACED, Font.PLAIN, 14))
  }

  it should "tell two faces of one family apart, though AWT calls both of a bundled pair plain" in {
    val regular = AwtFonts.spec(bundled("/fonts/CourierPrime-Regular.ttf"))
    val bold    = AwtFonts.spec(bundled("/fonts/CourierPrime-Bold.ttf"))
    regular.family shouldBe bold.family
    regular should not be bold
  }
