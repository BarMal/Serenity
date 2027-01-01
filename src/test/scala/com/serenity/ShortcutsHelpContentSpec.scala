package com.serenity

import com.serenity.config.{AppConfig, EditorKeyAction, HotkeyAction, shown}
import com.serenity.state.models.ShortcutsHelpContent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ShortcutsHelpContentSpec extends AnyFlatSpec with Matchers:

  "ShortcutsHelpContent.build" should "produce one entry per bound global hotkey action, sourced from the real config" in {
    val groups = ShortcutsHelpContent.build(AppConfig.default)
    val files  = groups.find(_.title == "Files").getOrElse(fail("Expected a Files group"))

    val saveEntry = files.entries.find(_.label == "Save").getOrElse(fail("Expected a Save entry"))
    saveEntry.keys shouldBe AppConfig.default.inputConfig.hotkeyConfig
      .bindingsFor(HotkeyAction.Save)
      .map(_.shown)
      .mkString(" / ")
  }

  it should "include a rebound action under its new keys, not its stale default" in {
    val rebound   = AppConfig.default.withHotkeyOverrideUnbindingConflicts(HotkeyAction.Save, "ctrl+alt+k")
    val groups    = ShortcutsHelpContent.build(rebound)
    val files     = groups.find(_.title == "Files").getOrElse(fail("Expected a Files group"))
    val saveEntry = files.entries.find(_.label == "Save").getOrElse(fail("Expected a Save entry"))

    saveEntry.keys shouldBe "Ctrl+Alt+K"
  }

  it should "carry the Toggle Shortcuts Help action's own binding (F1 by default)" in {
    val groups = ShortcutsHelpContent.build(AppConfig.default)
    val view   = groups.find(_.title == "View").getOrElse(fail("Expected a View group"))

    view.entries.find(_.label == "Toggle Shortcuts Help").map(_.keys) shouldBe Some("F1")
  }

  it should "include a caret group covering the editor's own movement keymap" in {
    val groups = ShortcutsHelpContent.build(AppConfig.default)
    val caret  = groups.find(_.title == "Moving the Caret").getOrElse(fail("Expected a caret group"))

    caret.entries.map(_.label) should contain("Move Left")
    val moveLeft = caret.entries.find(_.label == "Move Left").get
    moveLeft.keys shouldBe AppConfig.default.inputConfig.focusedKeymapConfig.editor
      .bindingsFor(EditorKeyAction.MoveLeft)
      .map(_.shown)
      .mkString(" / ")
  }

  it should "never return an empty group" in
    ShortcutsHelpContent.build(AppConfig.default).foreach(_.entries should not be empty)

  it should "section the shortcuts by purpose, the application's before the editor's" in {
    ShortcutsHelpContent.build(AppConfig.default).map(_.title) shouldBe List(
      "Navigation",
      "Files",
      "Editing",
      "View",
      "Moving the Caret",
      "Selecting Text",
      "Typing and Deleting",
      "Searching"
    )
  }

  it should "list extending to the document's start and end under selecting text" in {
    val groups    = ShortcutsHelpContent.build(AppConfig.default)
    val selection = groups.find(_.title == "Selecting Text").getOrElse(fail("Expected a selection group"))

    selection.entries.map(_.label) should contain allOf (
      "Extend Selection To Start Of File",
      "Extend Selection To End Of File"
    )
  }

  it should "list every bound shortcut exactly once" in {
    val config = AppConfig.default.inputConfig
    val bound = HotkeyAction.values.count(config.hotkeyConfig.bindingsFor(_).nonEmpty) +
      EditorKeyAction.values.count(config.focusedKeymapConfig.editor.bindingsFor(_).nonEmpty)

    ShortcutsHelpContent.build(AppConfig.default).flatMap(_.entries) should have size bound.toLong
  }
