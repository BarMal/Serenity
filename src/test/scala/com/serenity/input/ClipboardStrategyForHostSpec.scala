package com.serenity.input

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ClipboardStrategyForHostSpec extends AnyFlatSpec with Matchers:

  private val nothingOnPath: String => Boolean = _ => false
  private val everything: String => Boolean    = _ => true
  private val noDisplay                        = Map.empty[String, String]
  private val x11                              = Map("DISPLAY" -> ":0")
  private val wayland                          = Map("WAYLAND_DISPLAY" -> "wayland-0")

  "ClipboardStrategy.forHost" should "reach the Linux clipboard through the session's own tool" in
    ClipboardHost.values.foreach { host =>
      ClipboardStrategy.forHost(host, "Linux", wayland, everything) shouldBe
        ClipboardStrategy.ExternalTool(ExternalClipboardTool.WlClipboard)
      ClipboardStrategy.forHost(host, "Linux", x11, everything) shouldBe
        ClipboardStrategy.ExternalTool(ExternalClipboardTool.Xclip)
    }

  it should "use pbcopy and pbpaste on macOS" in
    ClipboardHost.values.foreach { host =>
      ClipboardStrategy.forHost(host, "Mac OS X", noDisplay, nothingOnPath) shouldBe
        ClipboardStrategy.ExternalTool(ExternalClipboardTool.Pbcopy)
    }

  it should "keep the system clipboard on Windows" in
    ClipboardHost.values.foreach { host =>
      ClipboardStrategy.forHost(host, "Windows 11", noDisplay, nothingOnPath) shouldBe ClipboardStrategy.Awt
    }

  it should "keep a Linux window's copies inside Serenity when no clipboard tool is installed" in {
    ClipboardStrategy.forHost(ClipboardHost.Window, "Linux", x11, nothingOnPath) shouldBe ClipboardStrategy.InProcess
  }

  it should "send a Linux terminal's copies through OSC 52 when no clipboard tool can reach a display" in {
    ClipboardStrategy.forHost(ClipboardHost.Terminal, "Linux", x11, nothingOnPath) shouldBe ClipboardStrategy.Osc52
    ClipboardStrategy.forHost(ClipboardHost.Terminal, "Linux", noDisplay, everything) shouldBe ClipboardStrategy.Osc52
  }

  "A window whose window system has its own clipboard" should "use it on Windows, so no AWT loads" in {
    ClipboardStrategy.forHost(
      ClipboardHost.Window,
      "Windows 11",
      noDisplay,
      nothingOnPath,
      windowHasClipboard = true
    ) shouldBe ClipboardStrategy.Host
  }

  // Do not "simplify" this to the window's own clipboard first: wl-copy, xclip and xsel keep serving a copy after
  // Serenity exits, while the copy a window holds goes when the window closes.
  it should "still prefer the Linux session's tool, which keeps the copy after Serenity exits" in {
    ClipboardStrategy.forHost(ClipboardHost.Window, "Linux", wayland, everything, windowHasClipboard = true) shouldBe
      ClipboardStrategy.ExternalTool(ExternalClipboardTool.WlClipboard)
    ClipboardStrategy.forHost(ClipboardHost.Window, "Linux", x11, everything, windowHasClipboard = true) shouldBe
      ClipboardStrategy.ExternalTool(ExternalClipboardTool.Xclip)
  }

  it should "use it on Linux when no clipboard tool is installed, instead of keeping copies inside Serenity" in {
    ClipboardStrategy.forHost(ClipboardHost.Window, "Linux", x11, nothingOnPath, windowHasClipboard = true) shouldBe
      ClipboardStrategy.Host
    ClipboardStrategy.forHost(ClipboardHost.Window, "Linux", wayland, nothingOnPath, windowHasClipboard = true) shouldBe
      ClipboardStrategy.Host
  }

  it should "keep pbcopy and pbpaste on macOS" in {
    ClipboardStrategy.forHost(
      ClipboardHost.Window,
      "Mac OS X",
      noDisplay,
      nothingOnPath,
      windowHasClipboard = true
    ) shouldBe
      ClipboardStrategy.ExternalTool(ExternalClipboardTool.Pbcopy)
  }

  "A terminal" should "not take a window's clipboard, which it has none of" in {
    ClipboardStrategy.forHost(ClipboardHost.Terminal, "Linux", x11, nothingOnPath, windowHasClipboard = true) shouldBe
      ClipboardStrategy.Osc52
    ClipboardStrategy.forHost(
      ClipboardHost.Terminal,
      "Windows 11",
      noDisplay,
      nothingOnPath,
      windowHasClipboard = true
    ) shouldBe
      ClipboardStrategy.Awt
  }
