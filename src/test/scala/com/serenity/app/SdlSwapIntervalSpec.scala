package com.serenity.app

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlSwapIntervalSpec extends AnyFlatSpec with Matchers:

  "The SDL window's swap interval" should "follow the vsync setting the Swing window's layer follows" in {
    SdlSwapInterval.property(vsync = true, Map.empty) shouldBe Some(SdlSwapInterval.Property -> "1")
    SdlSwapInterval.property(vsync = false, Map.empty) shouldBe Some(SdlSwapInterval.Property -> "0")
  }

  it should "leave alone a value given on the command line" in {
    SdlSwapInterval.property(vsync = true, Map(SdlSwapInterval.Property -> "0")) shouldBe None
  }

  it should "wait for the display only when the property says 1" in {
    SdlSwapInterval.of(Map(SdlSwapInterval.Property -> "1")) shouldBe 1
    SdlSwapInterval.of(Map(SdlSwapInterval.Property -> "0")) shouldBe 0
    SdlSwapInterval.of(Map.empty) shouldBe 0
  }

  "Timings" should "name the SDL window as what presents them, and otherwise the renderer" in {
    WindowHostChoice.Sdl3.timedAs("skia-raster") shouldBe "sdl3"
    WindowHostChoice.Swing.timedAs("skia") shouldBe "skia"
  }
