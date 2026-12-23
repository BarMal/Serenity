package com.serenity.app

import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.display.{RefreshRate, Screen}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MachineKeyScreenSpec extends AnyFlatSpec with Matchers:

  private val screen = Screen(1920, 1080, 1920, 1040, DeviceScale(2.0, 2.0), RefreshRate.of(60))

  "MachineKey.current" should "name the screen as its size at its scale" in {
    MachineKey.current(Some(screen)).display shouldBe "1920x1080@2.0"
  }

  it should "say the screen is unknown when there is none" in {
    MachineKey.current(None).display shouldBe "unknown"
  }
