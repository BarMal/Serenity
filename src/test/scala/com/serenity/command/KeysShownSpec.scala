package com.serenity.command

import java.io.IOException
import java.nio.file.Path

import com.serenity.config.{
  AppConfig,
  HotkeyAction,
  HotkeyOverrides,
  HotkeyTrigger,
  ModalKeyAction,
  SummonConfig,
  label,
  labelModifiers,
  shown
}
import com.serenity.keystroke.Modifier
import com.serenity.rope.Balance
import com.serenity.state.models.{
  AppState,
  BufferId,
  FileFailureNotice,
  Notice,
  NoticeLevel,
  NoticePrompt,
  NoticePromptId,
  PanelArrangement,
  ShortcutsHelpContent
}
import com.serenity.ui.layout.{LayoutRect, NoticeContent, PanelArrangementComposition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every key shown to a person is written the way the menus write it, on the platform it runs on. */
class KeysShownSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val hotkeys = AppConfig.default.inputConfig.hotkeyConfig
  private def keyOf(action: HotkeyAction): HotkeyTrigger =
    hotkeys.bindingsFor(action).headOption.getOrElse(fail(s"$action has no default key"))

  "A shown key" should "be written as the menus write it on this platform" in {
    val trigger = HotkeyTrigger.parse("ctrl+shift+p").getOrElse(fail("unparsable"))

    trigger.shown shouldBe trigger.label(HotkeyOverrides.runningOs)
  }

  "Modifiers on their own" should "be written as the menus write them, Cmd on macOS" in {
    labelModifiers(Set(Modifier.Meta, Modifier.Shift), "Mac OS X") shouldBe "Cmd+Shift"
    labelModifiers(Set(Modifier.Alt, Modifier.Ctrl), "Linux") shouldBe "Ctrl+Alt"
  }

  "The palette" should "show a command's key as the menus do" in {
    CommandKeyBindings.displayed(hotkeys)("save") shouldBe keyOf(HotkeyAction.Save).shown
  }

  "A keymap row in Settings" should "show its keys as the menus do" in {
    val save = CommandRunnerSettingsKeymapItems
      .buildKeymapInputItems(AppConfig.default.inputConfig)
      .find(_.id == "keymap-global-save")
      .getOrElse(fail("no Save row"))

    save.currentValue shouldBe hotkeys.bindingsFor(HotkeyAction.Save).map(_.shown).mkString(", ")
  }

  "The shortcuts help" should "show each action's keys as the menus do" in {
    val save = ShortcutsHelpContent
      .build(AppConfig.default)
      .flatMap(_.entries)
      .find(_.label == "Save")
      .getOrElse(fail("no Save entry"))

    save.keys shouldBe hotkeys.bindingsFor(HotkeyAction.Save).map(_.shown).mkString(" / ")
  }

  "A failed save" should "offer its keys as the menus write them" in {
    val notice =
      FileFailureNotice.fileSaveFailed(BufferId(1), Path.of("notes.md"), new IOException("boom"), AppConfig.default)

    notice.hint shouldBe Some(
      s"${keyOf(HotkeyAction.Save).shown} retry · ${keyOf(HotkeyAction.SaveAs).shown} save as · Esc dismiss"
    )
  }

  "The panel arrangement" should "name its keys as the menus write them" in {
    val bindings                    = ModalKeyAction.defaultBindings
    def key(action: ModalKeyAction) = bindings.getOrElse(action, Nil).headOption.fold("")(_.shown)
    val texts = PanelArrangementComposition
      .forArrangement(PanelArrangement.of(AppState.initial), LayoutRect(0, 0, 160, 30), bindings)
      .paintBoxes
      .flatMap(_.text)

    texts should contain(
      s"${key(ModalKeyAction.MoveItemUp)}/${key(ModalKeyAction.MoveItemDown)} move · Enter show/hide · Esc close"
    )
  }

  "A focused notice that asks a question" should "name its keys capitalised" in {
    val notice = Notice(
      NoticeLevel.Info,
      "Import the build?",
      prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now")))
    )
    val rows = NoticeContent
      .resolve(
        notice,
        LayoutRect(0, 0, 120, 6),
        NoticeContent.NoticeDisplay(focused = true, focusKey = None, queued = 0)
      )
      .rows

    rows.flatMap(_.segments).map(_.text) should contain("Left/Right choose, Enter confirm, Esc dismiss")
  }

  private val summon                = CommandRunnerSettingsInputItemsSummon.items(SummonConfig())
  private def summonRow(id: String) = summon.find(_.id == id).getOrElse(fail(s"no $id row"))

  "The summon chord row" should "show its value, default and hint as the menus write keys" in {
    val row = summonRow("summon-modifiers")

    row.currentValue shouldBe labelModifiers(SummonConfig().modifiers, HotkeyOverrides.runningOs)
    row.defaultValue shouldBe Some(labelModifiers(SummonConfig().modifiers, HotkeyOverrides.runningOs))
    row.hint should include("such as Alt+Shift or Ctrl+Alt")
  }

  it should "take a chord typed the way it is shown, as well as the config spelling" in {
    val row = summonRow("summon-modifiers")

    row.parse("Alt+Shift") shouldBe row.parse("alt+shift")
    row.parse("Alt+Shift") should not be empty
    row.parse("Cmd+Shift") shouldBe row.parse("meta+shift")
    row.parse("Cmd+Shift") should not be empty
  }

  "The summon lock row" should "show its key and hint as the menus write keys, and take what it shows" in {
    val row = summonRow("summon-lock")

    row.currentValue shouldBe SummonConfig().lock.shown
    row.hint should include("Space, Enter, Tab, Backspace or a letter")
    row.parse(row.currentValue) shouldBe row.parse(SummonConfig().lock.render)
    row.parse(row.currentValue) should not be empty
  }
