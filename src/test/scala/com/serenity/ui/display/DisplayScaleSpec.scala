package com.serenity.ui.display

import com.serenity.ui.display.DisplayScale.DeviceScale
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DisplayScaleSpec extends AnyFlatSpec with Matchers:

  "DisplayScale.One" should "be an identity device scale on both axes" in {
    DisplayScale.One shouldBe DeviceScale(1.0, 1.0)
  }
