package com.serenity.state.models

import com.serenity.config.MenuBarMode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MenuBarStateSpec extends AnyFlatSpec with Matchers:

  import MenuBarState.Presence

  "The in-app menu bar's presence" should "follow ui.menu_bar in a window that draws its own bar" in {
    Presence.of(MenuBarMode.Hidden, drawnInApp = true) shouldBe Presence.Absent
    Presence.of(MenuBarMode.Alt, drawnInApp = true) shouldBe Presence.OnAlt
    Presence.of(MenuBarMode.Visible, drawnInApp = true) shouldBe Presence.Always
  }

  it should "be absent wherever the window shows a menu bar of its own, or none" in
    MenuBarMode.values.foreach(mode => Presence.of(mode, drawnInApp = false) shouldBe Presence.Absent)

  "The in-app menu bar" should "not be shown until a window says it draws one" in {
    MenuBarState.Off.shown shouldBe false
    MenuBarState.Off.opened(0) shouldBe MenuBarState.Off
  }

  it should "always be shown when ui.menu_bar is visible, with or without a menu open" in {
    val always = MenuBarState(Presence.Always)
    always.shown shouldBe true
    always.opened(2).closed.shown shouldBe true
  }

  it should "be shown on Alt only while revealed or while one of its menus is open" in {
    val onAlt = MenuBarState(Presence.OnAlt)
    onAlt.shown shouldBe false
    onAlt.revealed.shown shouldBe true
    onAlt.opened(1).shown shouldBe true
    onAlt.revealed.opened(1).dismissed.shown shouldBe false
  }

  it should "say which title's menu is open" in {
    MenuBarState(Presence.Always).opened(3).open shouldBe Some(3)
    MenuBarState(Presence.Always).opened(3).closed.open shouldBe None
  }

  it should "keep an always-shown bar shown when dismissed, closing only its menu" in {
    val dismissed = MenuBarState(Presence.Always).opened(0).dismissed
    (dismissed.shown, dismissed.open) shouldBe (true, None)
  }
