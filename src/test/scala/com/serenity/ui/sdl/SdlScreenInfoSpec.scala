package com.serenity.ui.sdl

import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.display.{DisplayScale, RefreshRate, Screen}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlScreenInfoSpec extends AnyFlatSpec with Matchers:

  "A screen from SDL's display" should "take its sizes from the bounds, its scale from the content scale and its rate" in {
    val display = SdlDisplay(SdlRect(0, 0, 2560, 1440), SdlRect(0, 32, 2560, 1408), 1.5f, Some(143.86f))
    SdlScreenInfo
      .screenOf(display) shouldBe Screen(2560, 1440, 2560, 1408, DeviceScale(1.5, 1.5), RefreshRate(144.0, false))
  }

  it should "never scale below one, and assume 60 Hz when SDL does not know the rate" in {
    val display = SdlDisplay(SdlRect(0, 0, 800, 600), SdlRect(0, 0, 800, 600), 0.0f, None)
    SdlScreenInfo.screenOf(display) shouldBe Screen(800, 600, 800, 600, DisplayScale.One, RefreshRate.Assumed60)
  }

  it should "be in logical pixels too where the desktop sizes windows in real ones" in {
    val display = SdlDisplay(SdlRect(0, 0, 3840, 2160), SdlRect(0, 64, 3840, 2096), 2.0f, None)
    SdlScreenInfo.screenOf(display, WindowUnits(2.0)) shouldBe
      Screen(1920, 1080, 1920, 1048, DeviceScale(2.0, 2.0), RefreshRate.Assumed60)
  }
