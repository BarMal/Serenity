package com.serenity.ui.sdl

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Frames get a render thread of their own only where a context handed to a second thread has been seen to draw and
  * swap (SdlGlThreadsNativeSpec): Linux, on Wayland. Elsewhere they share the window's thread, as before (#2380).
  */
class RenderThreadingSpec extends AnyFlatSpec with Matchers:

  "The render threading for an OS" should "be a thread of its own on Linux" in {
    RenderThreading.forOs("Linux") shouldBe RenderThreading.Separate
  }

  it should "share the window's thread on macOS, where Cocoa wants windows on the main thread and nothing is verified" in {
    RenderThreading.forOs("Mac OS X") shouldBe RenderThreading.Shared
  }

  it should "share the window's thread on Windows and anything else not yet verified" in {
    RenderThreading.forOs("Windows 11") shouldBe RenderThreading.Shared
    RenderThreading.forOs("FreeBSD") shouldBe RenderThreading.Shared
  }
