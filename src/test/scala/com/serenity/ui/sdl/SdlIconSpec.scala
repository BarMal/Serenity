package com.serenity.ui.sdl

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlIconSpec extends AnyFlatSpec with Matchers:

  "A window icon" should "be shown on drivers with a desktop to show it" in
    List(Some("x11"), Some("wayland"), Some("windows"), Some("cocoa"), None).foreach(driver =>
      withClue(s"$driver: ")(SdlIcon.shownOn(driver) shouldBe true)
    )

  it should "not be asked of drivers that draw no desktop, which would only refuse it" in
    List(Some("offscreen"), Some("dummy")).foreach(driver =>
      withClue(s"$driver: ")(SdlIcon.shownOn(driver) shouldBe false)
    )
