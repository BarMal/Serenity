package com.serenity.ui.sdl

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The hints SDL is started with (#2380, #3035). */
class SdlInitHintsSpec extends AnyFlatSpec with Matchers:

  "SDL's start-up hints" should "ask for EGL on every driver, since Skia finds GL functions through an EGL context" in {
    Sdl.initHints(None) should contain("SDL_VIDEO_FORCE_EGL" -> "1")
  }

  it should "name the video driver only when one is chosen" in {
    Sdl.initHints(Some("wayland")) should contain("SDL_VIDEO_DRIVER" -> "wayland")
    Sdl.initHints(None).map(_._1) should not contain "SDL_VIDEO_DRIVER"
  }
