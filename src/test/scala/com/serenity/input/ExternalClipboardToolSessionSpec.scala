package com.serenity.input

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ExternalClipboardToolSessionSpec extends AnyFlatSpec with Matchers:

  private val everything: String => Boolean = _ => true
  private val wayland                       = Map("WAYLAND_DISPLAY" -> "wayland-0")
  private val x11                           = Map("DISPLAY" -> ":0")

  "ExternalClipboardTool.forSession" should "use the Wayland tool in a Wayland session" in {
    ExternalClipboardTool.forSession(wayland ++ x11, everything) shouldBe Some(ExternalClipboardTool.WlClipboard)
  }

  it should "use an X11 tool in a Wayland session that also runs XWayland, when the Wayland tool is missing" in {
    ExternalClipboardTool.forSession(wayland ++ x11, Set("xsel")) shouldBe Some(ExternalClipboardTool.Xsel)
  }

  it should "never use the Wayland tool in an X11 session, which has no compositor for it" in {
    ExternalClipboardTool.forSession(x11, everything) shouldBe Some(ExternalClipboardTool.Xclip)
    ExternalClipboardTool.forSession(x11, Set("wl-copy", "wl-paste")) shouldBe None
  }

  it should "find nothing without a session" in {
    ExternalClipboardTool.forSession(Map.empty, everything) shouldBe None
  }

  "pbcopy and pbpaste" should "run in a UTF-8 locale, so text other than ASCII survives" in {
    ExternalClipboardTool.Pbcopy.writeCommand shouldBe List("pbcopy")
    ExternalClipboardTool.Pbcopy.readCommand shouldBe List("pbpaste")
    ExternalClipboardTool.Pbcopy.environment shouldBe Map("LC_CTYPE" -> "UTF-8")
  }
