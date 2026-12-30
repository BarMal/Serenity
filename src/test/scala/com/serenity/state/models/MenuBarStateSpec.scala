package com.serenity.state.models

import com.serenity.config.{AppConfig, HotkeyAction, HotkeyTrigger, MenuBarMode, MenuLetterUnderline}
import com.serenity.keystroke.{InputKey, Modifier}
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

  "The menu bar's underlined letters, set to show on Alt," should "not show on a bar at rest" in {
    MenuBarState(Presence.Always).lettersShown(MenuLetterUnderline.OnAlt) shouldBe false
  }

  it should "show while Alt is held, and go when it is let go" in {
    val held = MenuBarState(Presence.Always).withAltHeld(true)
    held.lettersShown(MenuLetterUnderline.OnAlt) shouldBe true
    held.withAltHeld(false).lettersShown(MenuLetterUnderline.OnAlt) shouldBe false
  }

  it should "show while the bar is revealed by Alt or has a menu open" in {
    MenuBarState(Presence.OnAlt).revealed.lettersShown(MenuLetterUnderline.OnAlt) shouldBe true
    MenuBarState(Presence.Always).opened(0).lettersShown(MenuLetterUnderline.OnAlt) shouldBe true
  }

  "The menu bar's underlined letters, set to always," should "show whenever the bar does" in {
    MenuBarState(Presence.Always).lettersShown(MenuLetterUnderline.Always) shouldBe true
    MenuBarState(Presence.OnAlt).lettersShown(MenuLetterUnderline.Always) shouldBe false
  }

  "Holding Alt" should "not show a bar kept for Alt by itself" in {
    MenuBarState(Presence.OnAlt).withAltHeld(true).shown shouldBe false
  }

  "Dismissing the bar" should "keep whether Alt is held, which only the key's release ends" in {
    MenuBarState(Presence.Always).withAltHeld(true).opened(0).dismissed.altHeld shouldBe true
  }

  private val titled = MenuBarState(Presence.Always, titles = List("File", "Edit", "View"))

  private def lettersUnder(config: AppConfig): List[Option[Char]] =
    titled.letters(config.inputConfig.hotkeyConfig).map(_.map(_.char))

  private val altE = HotkeyTrigger(InputKey.Character, Some('e'), Set(Modifier.Alt))

  "The menu bar's letters" should "be each title's first letter where the keymap binds none of them under Alt" in {
    lettersUnder(AppConfig.default) shouldBe List(Some('F'), Some('E'), Some('V'))
  }

  it should "move off a letter the user binds under Alt, and come back when the binding is reset" in {
    val bound = AppConfig.default.withHotkeyConfig(
      AppConfig.default.inputConfig.hotkeyConfig.withBinding(HotkeyAction.Save, altE)
    )
    bound.inputConfig.hotkeyConfig.bindings(HotkeyAction.Save) shouldBe List(altE)
    lettersUnder(bound) shouldBe List(Some('F'), Some('d'), Some('V'))
    lettersUnder(bound.resetHotkeyOverride(HotkeyAction.Save)) shouldBe List(Some('F'), Some('E'), Some('V'))
  }

  it should "keep a letter bound with Ctrl as well, which is not Alt alone" in {
    val ctrlAltE = altE.copy(modifiers = Set(Modifier.Alt, Modifier.Ctrl))
    val bound =
      AppConfig.default.withHotkeyConfig(
        AppConfig.default.inputConfig.hotkeyConfig.withBinding(HotkeyAction.Save, ctrlAltE)
      )
    lettersUnder(bound) shouldBe List(Some('F'), Some('E'), Some('V'))
  }
