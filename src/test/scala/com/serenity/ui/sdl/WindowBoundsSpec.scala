package com.serenity.ui.sdl

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WindowBoundsSpec extends AnyFlatSpec with Matchers:

  "A window's bounds" should "take in the frame the window system draws around its own area" in {
    WindowBounds.of(
      position = (100, 100),
      size = (800, 600),
      borders = WindowBorders(top = 24, left = 4, bottom = 8, right = 4)
    ) shouldBe
      WindowBounds(outer = SdlRect(96, 76, 808, 632), inner = SdlRect(100, 100, 800, 600))
  }

  it should "be the window's own area on both counts when the window system draws no frame" in {
    WindowBounds.of(position = (0, 0), size = (640, 480), borders = WindowBorders.None) shouldBe
      WindowBounds(outer = SdlRect(0, 0, 640, 480), inner = SdlRect(0, 0, 640, 480))
  }
