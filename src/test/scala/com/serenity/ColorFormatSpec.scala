package com.serenity

import java.awt.Color

import com.serenity.ui.color.RenderColor
import com.serenity.ui.terminal.AwtColours
import com.serenity.ui.theme.ColorFormat
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ColorFormatSpec extends AnyFlatSpec with Matchers:

  "toHex" should "format an opaque color as uppercase #RRGGBB regardless of the withAlpha flag" in {
    val color = RenderColor.fromRgba(0x12, 0x34, 0x56)
    ColorFormat.toHex(color, withAlpha = false) shouldBe "#123456"
    ColorFormat.toHex(color, withAlpha = true) shouldBe "#123456"
  }

  it should "zero-pad single-digit channels" in {
    ColorFormat.toHex(RenderColor.fromRgba(0, 5, 255), withAlpha = false) shouldBe "#0005FF"
  }

  it should "append an uppercase alpha byte only when withAlpha is true and the color is non-opaque" in {
    val translucent = RenderColor.fromRgba(0xcc, 0x66, 0x33, 0x80)
    ColorFormat.toHex(translucent, withAlpha = true) shouldBe "#CC663380"
    ColorFormat.toHex(translucent, withAlpha = false) shouldBe "#CC6633"
  }

  it should "omit the alpha suffix for a fully-opaque color even when withAlpha is true" in {
    val opaque = RenderColor.fromRgba(0x33, 0x66, 0x99, 255)
    ColorFormat.toHex(opaque, withAlpha = true) shouldBe "#336699"
  }

  it should "round-trip through java.awt.Color parsing" in {
    val color = RenderColor.fromRgba(0x1a, 0x2b, 0x3c)
    val hex   = ColorFormat.toHex(color, withAlpha = false)
    AwtColours.fromAwt(Color.decode(hex)) shouldBe color
  }

  "RenderColor's withAlpha" should "replace only the alpha channel, keeping RGB intact" in {
    val color  = RenderColor.fromRgba(10, 20, 30, 200)
    val result = color.withAlpha(50)
    result.red shouldBe 10
    result.green shouldBe 20
    result.blue shouldBe 30
    result.alpha shouldBe 50
  }

  it should "return the same value when the requested alpha already matches" in {
    val color = RenderColor.fromRgba(10, 20, 30, 200)
    color.withAlpha(200) shouldBe color
  }

  it should "support zeroing alpha out entirely" in {
    val color = RenderColor.fromRgba(1, 2, 3, 255)
    color.withAlpha(0).alpha shouldBe 0
  }
end ColorFormatSpec
