package com.serenity.state.models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FullScreenRequestSpec extends AnyFlatSpec with Matchers:

  "A full-screen request" should "toggle against whatever the window is now" in {
    FullScreenRequest.Toggle.wantsFullScreen(fullScreenNow = false) shouldBe true
    FullScreenRequest.Toggle.wantsFullScreen(fullScreenNow = true) shouldBe false
  }

  it should "enter or leave regardless of the window's state, so asking twice changes nothing more" in {
    List(false, true).foreach { now =>
      FullScreenRequest.Enter.wantsFullScreen(now) shouldBe true
      FullScreenRequest.Leave.wantsFullScreen(now) shouldBe false
    }
  }

  it should "come from a preset's choice, which may be to leave the window alone" in {
    FullScreenRequest.fromPreset(Some(true)) shouldBe Some(FullScreenRequest.Enter)
    FullScreenRequest.fromPreset(Some(false)) shouldBe Some(FullScreenRequest.Leave)
    FullScreenRequest.fromPreset(None) shouldBe None
  }
