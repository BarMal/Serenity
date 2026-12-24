package com.serenity.ui.sdl

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Frames share the window's thread unless a render thread is asked for (#2380): on a saturated software renderer the
  * extra thread lengthens the tail, so it waits for a machine that shows it winning.
  */
class RenderThreadingSpec extends AnyFlatSpec with Matchers:

  "The render threading" should "share the window's thread when nothing asks otherwise" in {
    RenderThreading.of(Map.empty) shouldBe RenderThreading.Shared
  }

  it should "give frames a thread of their own when -Dserenity.sdl.renderThread=separate asks for it" in {
    RenderThreading.of(Map("serenity.sdl.renderThread" -> "separate")) shouldBe RenderThreading.Separate
  }

  it should "share the window's thread when asked to, and for any value it does not know" in {
    RenderThreading.of(Map("serenity.sdl.renderThread" -> "shared")) shouldBe RenderThreading.Shared
    RenderThreading.of(Map("serenity.sdl.renderThread" -> "sideways")) shouldBe RenderThreading.Shared
  }
