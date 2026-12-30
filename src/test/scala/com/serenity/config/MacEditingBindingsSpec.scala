package com.serenity.config

import com.serenity.keystroke.{InputKey, Modifier}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** macOS moves by word on Option and by line or document on Cmd, system-wide; the editor's defaults follow it there and
  * leave every other platform as it was. Directional focus moves off Option+Arrow on macOS so the two never collide.
  */
class MacEditingBindingsSpec extends AnyFlatSpec with Matchers:

  private val mac   = "Mac OS X"
  private val linux = "Linux"

  private def key(input: InputKey, modifiers: Modifier*): HotkeyTrigger = HotkeyTrigger(input, None, modifiers.toSet)

  private def editor(os: String, action: EditorKeyAction): List[HotkeyTrigger] =
    EditorKeyAction.defaultBindingsFor(os).getOrElse(action, Nil)

  "The macOS editor defaults" should "move by word on Option+Left/Right and extend by word on Option+Shift" in {
    editor(mac, EditorKeyAction.MoveWordLeft) should contain(key(InputKey.ArrowLeft, Modifier.Alt))
    editor(mac, EditorKeyAction.MoveWordRight) should contain(key(InputKey.ArrowRight, Modifier.Alt))
    editor(mac, EditorKeyAction.ExtendSelectionWordLeft) should contain(
      key(InputKey.ArrowLeft, Modifier.Alt, Modifier.Shift)
    )
    editor(mac, EditorKeyAction.ExtendSelectionWordRight) should contain(
      key(InputKey.ArrowRight, Modifier.Alt, Modifier.Shift)
    )
  }

  they should "go to the start and end of the line on Cmd+Left/Right, and extend there on Cmd+Shift" in {
    editor(mac, EditorKeyAction.MoveToStart) should contain(key(InputKey.ArrowLeft, Modifier.Meta))
    editor(mac, EditorKeyAction.MoveToEnd) should contain(key(InputKey.ArrowRight, Modifier.Meta))
    editor(mac, EditorKeyAction.ExtendSelectionToLineStart) should contain(
      key(InputKey.ArrowLeft, Modifier.Meta, Modifier.Shift)
    )
    editor(mac, EditorKeyAction.ExtendSelectionToLineEnd) should contain(
      key(InputKey.ArrowRight, Modifier.Meta, Modifier.Shift)
    )
  }

  they should "go to the start and end of the document on Cmd+Up/Down" in {
    editor(mac, EditorKeyAction.MoveToStartOfFile) should contain(key(InputKey.ArrowUp, Modifier.Meta))
    editor(mac, EditorKeyAction.MoveToEndOfFile) should contain(key(InputKey.ArrowDown, Modifier.Meta))
  }

  they should "extend to the start and end of the document on Cmd+Shift+Up/Down" in {
    editor(mac, EditorKeyAction.ExtendSelectionToStartOfFile) should contain(
      key(InputKey.ArrowUp, Modifier.Meta, Modifier.Shift)
    )
    editor(mac, EditorKeyAction.ExtendSelectionToEndOfFile) should contain(
      key(InputKey.ArrowDown, Modifier.Meta, Modifier.Shift)
    )
  }

  they should "keep every binding the other platforms have" in
    EditorKeyAction.defaultBindingsFor(linux).foreach { (action, triggers) =>
      editor(mac, action) should contain allElementsOf triggers
    }

  "The other platforms' editor defaults" should "be unchanged" in {
    EditorKeyAction.defaultBindingsFor(linux).getOrElse(EditorKeyAction.MoveWordLeft, Nil) shouldBe
      List(key(InputKey.ArrowLeft, Modifier.Ctrl))
    EditorKeyAction
      .defaultBindingsFor(linux)
      .values
      .flatten
      .filter(_.modifiers == Set(Modifier.Alt))
      .map(_.keyType) should
      not contain InputKey.ArrowLeft
  }

  "Every platform's editor defaults" should "extend to the start and end of the document on Ctrl+Shift+Home/End" in
    List(mac, linux).foreach { os =>
      editor(os, EditorKeyAction.ExtendSelectionToStartOfFile) should contain(
        key(InputKey.Home, Modifier.Ctrl, Modifier.Shift)
      )
      editor(os, EditorKeyAction.ExtendSelectionToEndOfFile) should contain(
        key(InputKey.End, Modifier.Ctrl, Modifier.Shift)
      )
    }

  "The other platforms' document-end extensions" should "not use Cmd" in
    List(EditorKeyAction.ExtendSelectionToStartOfFile, EditorKeyAction.ExtendSelectionToEndOfFile).foreach { action =>
      editor(linux, action).filter(_.modifiers.contains(Modifier.Meta)) shouldBe empty
    }

  "Directional focus" should "move to Cmd+Option+Arrow on macOS and stay on Alt+Arrow elsewhere" in {
    HotkeyConfig.defaultBindingsFor(mac).getOrElse(HotkeyAction.FocusLeft, Nil) shouldBe
      List(key(InputKey.ArrowLeft, Modifier.Meta, Modifier.Alt))
    HotkeyConfig.defaultBindingsFor(linux).getOrElse(HotkeyAction.FocusLeft, Nil) shouldBe
      List(key(InputKey.ArrowLeft, Modifier.Alt))
  }

  "On macOS, no editor default" should "share a key with a global default" in {
    val global = HotkeyConfig.defaultBindingsFor(mac).values.flatten.toSet
    EditorKeyAction.defaultBindingsFor(mac).values.flatten.filter(global.contains) shouldBe empty
  }
