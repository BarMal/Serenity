package com.serenity.ui.sdl

import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WindowUnitsSpec extends AnyFlatSpec with Matchers:

  "The units SDL sizes a window in" should "be real pixels on X11 and Windows, as many to a logical one as the desktop's scale" in {
    WindowUnits.of(Some("x11"), 2.0) shouldBe WindowUnits(2.0)
    WindowUnits.of(Some("windows"), 1.25) shouldBe WindowUnits(1.25)
  }

  they should "be logical pixels elsewhere, whatever scale is stated, since the framebuffer already has it" in {
    WindowUnits.of(Some("wayland"), 2.0) shouldBe WindowUnits.Logical
    WindowUnits.of(Some("cocoa"), 2.0) shouldBe WindowUnits.Logical
    WindowUnits.of(None, 2.0) shouldBe WindowUnits.Logical
  }

  they should "never be fewer than one to a logical pixel, as nothing is drawn below its own size" in {
    WindowUnits.of(Some("x11"), 0.0) shouldBe WindowUnits.Logical
    WindowUnits.of(Some("x11"), 0.83) shouldBe WindowUnits.Logical
  }

  they should "give back every size they were asked for, so a saved window size does not shrink" in {
    val scales = List(1.0, 1.1458333333333333, 1.25, 1.5, 1.75, 2.0, 2.5, 3.0)
    val lost = for scale <- scales; size <- 1 to 3000; units = WindowUnits(scale)
    yield (scale, size, units.toLogical(units.toWindow(size)))
    lost.filter((_, size, back) => size != back) shouldBe empty
  }

  they should "place a pointer in the logical pixel it is over" in {
    val units = WindowUnits(2.0)
    List(0f, 1.9f, 2f, 201f).map(units.pointer) shouldBe List(0, 0, 1, 100)
    WindowUnits.Logical.pointer(83.9f) shouldBe 83
  }

  they should "cover a logical rect" in {
    WindowUnits(2.0).toWindow(PixelRect(10, 20, 2, 16)) shouldBe SdlRect(20, 40, 4, 32)
    WindowUnits(1.5).toWindow(PixelRect(11, 21, 1, 17)) shouldBe SdlRect(16, 31, 2, 26)
  }
