package com.serenity.ui.host

import com.serenity.config.WindowChromeMode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which window draws its own title bar. The Swing window's rule is pinned by `SwingWindowChromeMetricsSpec` and
  * `SwingWindowChromeEnvironmentSpec`; the SDL window's differs only where SDL can do what Swing cannot.
  */
class WindowChromePolicySpec extends AnyFlatSpec with Matchers:

  private val sway  = Map("SWAYSOCK" -> "/run/user/1000/sway-ipc.sock")
  private val gnome = Map("XDG_CURRENT_DESKTOP" -> "GNOME")

  "An SDL window" should "draw its own title bar on Linux unless a tiling compositor manages it" in {
    WindowChromePolicy.customOnSdl(WindowChromeMode.Auto, "Linux", gnome) shouldBe true
    WindowChromePolicy.customOnSdl(WindowChromeMode.Auto, "Linux", sway) shouldBe false
  }

  it should "keep the system's title bar under Auto on Windows and macOS, and whenever native is asked for" in {
    WindowChromePolicy.customOnSdl(WindowChromeMode.Auto, "Windows 11", Map.empty) shouldBe false
    WindowChromePolicy.customOnSdl(WindowChromeMode.Auto, "Mac OS X", Map.empty) shouldBe false
    WindowChromePolicy.customOnSdl(WindowChromeMode.Native, "Linux", gnome) shouldBe false
    WindowChromePolicy.customOnSdl(WindowChromeMode.NativeThemed, "Linux", gnome) shouldBe false
  }

  it should "draw its own when custom is asked for, even under a tiling compositor, but never on macOS" in {
    WindowChromePolicy.customOnSdl(WindowChromeMode.Custom, "Linux", sway) shouldBe true
    WindowChromePolicy.customOnSdl(WindowChromeMode.Custom, "Windows 11", Map.empty) shouldBe true
    WindowChromePolicy.customOnSdl(WindowChromeMode.Custom, "Mac OS X", Map.empty) shouldBe false
  }

  "A tiling compositor" should "be told from the environment alone" in {
    WindowChromePolicy.isTilingCompositor(sway) shouldBe true
    WindowChromePolicy.isTilingCompositor(Map("XDG_CURRENT_DESKTOP" -> "ubuntu:Hyprland")) shouldBe true
    WindowChromePolicy.isTilingCompositor(gnome) shouldBe false
    WindowChromePolicy.isTilingCompositor(Map("SWAYSOCK" -> "  ")) shouldBe false
  }
