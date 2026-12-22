package com.serenity.input

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ClipboardStrategyForHostSpec extends AnyFlatSpec with Matchers:

  private val nothingOnPath: String => Boolean = _ => false
  private val noDisplay                        = Map.empty[String, String]

  "ClipboardStrategy.forHost" should "give the window the system clipboard on every OS" in {
    List("Linux", "Mac OS X", "Windows 11").foreach { os =>
      ClipboardStrategy.forHost(ClipboardHost.Window, os, noDisplay, nothingOnPath) shouldBe ClipboardStrategy.Awt
    }
  }

  it should "give a terminal the system clipboard when an X11 or Wayland display is reachable" in {
    ClipboardStrategy.forHost(ClipboardHost.Terminal, "Linux", Map("DISPLAY" -> ":0"), nothingOnPath) shouldBe
      ClipboardStrategy.Awt
    ClipboardStrategy.forHost(
      ClipboardHost.Terminal,
      "Linux",
      Map("WAYLAND_DISPLAY" -> "wayland-0"),
      nothingOnPath
    ) shouldBe ClipboardStrategy.Awt
  }

  it should "treat macOS and Windows as always having a display" in {
    ClipboardStrategy.forHost(ClipboardHost.Terminal, "Mac OS X", noDisplay, nothingOnPath) shouldBe
      ClipboardStrategy.Awt
    ClipboardStrategy.forHost(ClipboardHost.Terminal, "Windows 11", noDisplay, nothingOnPath) shouldBe
      ClipboardStrategy.Awt
  }

  it should "send a display-less terminal's copies through OSC 52, even with a clipboard tool installed" in {
    ClipboardStrategy.forHost(ClipboardHost.Terminal, "Linux", Map("DISPLAY" -> ""), _ => true) shouldBe
      ClipboardStrategy.Osc52
  }
