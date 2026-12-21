package com.serenity.config

import com.serenity.command.{
  Availability,
  CommandAvailability,
  CommandCategory,
  CommandId,
  CommandKeyBindings,
  CommandRegistry,
  CommandRunnerContext
}
import com.serenity.keystroke.events.RunCommand
import com.serenity.keystroke.translators.TextHotkeyConverters
import com.serenity.keystroke.{InputKey, KeyStrokeInfo}
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Notice, NoticeLevel, NoticePrompt, NoticePromptId}
import com.serenity.state.reducers.NoticeReducer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** F6 toggles focus on a question notice, and the same command is in the palette for anyone who has rebound it. */
class FocusNoticeHotkeySpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val platforms = List("Linux", "Windows 11", "Mac OS X")

  "Focus Notice" should "default to plain F6 on every platform" in
    platforms.foreach { osName =>
      HotkeyConfig.defaultBindingsFor(osName)(HotkeyAction.FocusNotice).map(_.render) shouldBe List("f6")
    }

  it should "take no key another action or command already has" in
    platforms.foreach { osName =>
      val config = HotkeyConfig.forOs(osName)
      HotkeyConfig.validate(config) shouldBe Right(())
      val others = HotkeyConfig
        .defaultBindingsFor(osName)
        .removed(HotkeyAction.FocusNotice)
        .valuesIterator
        .flatten
        .toList ++ config.commandBindings.valuesIterator.flatten
      others.filter(_.render == "f6") shouldBe Nil
    }

  it should "run the focus-notice command from F6" in {
    val converter = TextHotkeyConverters.hotkeyConverter(
      AppConfig.default.withHotkeyConfig(HotkeyConfig.forOs("Linux"))
    )

    converter.lift(KeyStrokeInfo(InputKey.F6, None, Set.empty)) shouldBe Some(RunCommand("focus-notice"))
  }

  it should "stand for a command the palette has, filed under View" in {
    val command = CommandKeyBindings.commandFor(HotkeyAction.FocusNotice)

    command shouldBe Some(CommandId("focus-notice"))
    CommandRegistry.withToggleUI.findCommand("focus-notice").map(_.label) shouldBe Some("Focus Notice Question")
    CommandRegistry.withToggleUI.findCommand("focus-notice").map(_.category) shouldBe Some(CommandCategory.View)
    HotkeyAction.FocusNotice.purpose shouldBe HotkeyPurpose.View
    HotkeyAction.FocusNotice.configKey shouldBe "focus_notice"
  }

  private val question = Notice(
    NoticeLevel.Info,
    "Import the build?",
    prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now")))
  )

  private def availability(state: AppState): Availability =
    val command = CommandRegistry.withToggleUI.findCommand("focus-notice").getOrElse(fail("no focus-notice command"))
    CommandAvailability.of(command, state.commandRunnerContext)

  it should "be greyed out in the palette, and refuse a key, while no question is shown" in {
    availability(AppState.initial) shouldBe a[Availability.Disabled]
    CommandKeyBindings.runnable(CommandRegistry.withToggleUI, "focus-notice", CommandRunnerContext.empty) shouldBe None
  }

  it should "be runnable once a question is shown" in {
    val asked = NoticeReducer.shown(AppState.initial, question, 0L)

    availability(asked).isRunnable shouldBe true
  }

  it should "stay runnable while the question has focus, so the same key leaves it" in {
    val focused = NoticeReducer.focusToggled(NoticeReducer.shown(AppState.initial, question, 0L))

    availability(focused).isRunnable shouldBe true
  }

  it should "not count a notice that asks nothing" in {
    val told = NoticeReducer.shown(AppState.initial, Notice(NoticeLevel.Error, "Couldn't save."), 0L)

    availability(told) shouldBe a[Availability.Disabled]
  }
