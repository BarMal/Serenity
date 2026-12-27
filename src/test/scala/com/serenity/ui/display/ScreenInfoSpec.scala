package com.serenity.ui.display

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ScreenInfoSpec extends AnyFlatSpec with Matchers:

  "ScreenInfo.none" should "report no screen, as a headless run has" in {
    ScreenInfo.none.defaultScreen.unsafeRunSync() shouldBe None
  }
