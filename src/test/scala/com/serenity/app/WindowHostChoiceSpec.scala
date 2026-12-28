package com.serenity.app

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WindowHostChoiceSpec extends AnyFlatSpec with Matchers:

  "The default window host" should "be SDL's on Linux and Swing's elsewhere" in {
    WindowHostChoice.defaultFor("Linux") shouldBe WindowHostChoice.Sdl3
    WindowHostChoice.defaultFor("Windows 11") shouldBe WindowHostChoice.Swing
    WindowHostChoice.defaultFor("Mac OS X") shouldBe WindowHostChoice.Swing
  }
