package com.serenity.state.components

import com.serenity.config.{AppConfig, HotkeyAction, HotkeyConfig, HotkeyTrigger}
import com.serenity.input.FocusedInputTranslator
import com.serenity.keystroke.events.{Event, GlobalAppEvent, RunCommand, Undo, Redo}
import com.serenity.keystroke.translators.TextHotkeyConverters
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Notice, NoticeLevel, NoticePrompt, NoticePromptId}
import com.serenity.state.reducers.NoticeReducer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** While a question has focus only it receives input, so a global chord that edits or moves in the editor (paste, undo,
  * redo, cut, find, tab and pane moves, a command the user bound) must turn into nothing. The chords that are not about
  * the editor (F6, the command palette, help, quit) keep working.
  *
  * The chords are read from [[TextHotkeyConverters.actionEvents]] and the config's command bindings, the two tables the
  * global translator is built from, so a chord added later is covered without editing this spec.
  */
class NoticeFocusEditingChordsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val userCommandChord = HotkeyTrigger(InputKey.Character, Some('j'), Set(Modifier.Ctrl, Modifier.Alt))

  private val hotkeys: HotkeyConfig =
    val linux = HotkeyConfig.forOs("Linux")
    linux.copy(commandBindings = linux.commandBindings + ("toggle-line-comment" -> List(userCommandChord)))

  private val translators = FocusedInputTranslator.TranslatorSet.forConfig(AppConfig.default.withHotkeyConfig(hotkeys))

  private val unfocused: AppState =
    NoticeReducer.shown(
      AppState.initial,
      Notice(
        NoticeLevel.Info,
        "Scala language server: New sbt workspace detected, would you like to import the build?",
        prompt = Some(NoticePrompt(NoticePromptId(3), List("Import build", "Not now")))
      ),
      0L
    )

  private val focused: AppState = NoticeReducer.focusToggled(unfocused)

  private def stroke(trigger: HotkeyTrigger): KeyStrokeInfo =
    KeyStrokeInfo(trigger.keyType, trigger.character, trigger.modifiers)

  private def translated(state: AppState, trigger: HotkeyTrigger): Event =
    FocusedInputTranslator.forState(state, translators).translate(stroke(trigger))

  private val kept: Set[HotkeyAction] = Set(
    HotkeyAction.ToggleCommandRunner,
    HotkeyAction.FocusNotice,
    HotkeyAction.Quit,
    HotkeyAction.ToggleShortcutsHelp
  )

  private val chordEvents: Map[HotkeyAction, Event] = TextHotkeyConverters.actionEvents.toMap

  "The global chord table" should "name an event for every hotkey action, so none escapes this spec" in {
    chordEvents.keySet shouldBe HotkeyAction.values.toSet
  }

  "A focused question" should "still receive the chords that are not about the editor" in
    kept.foreach { action =>
      hotkeys.bindingsFor(action).foreach { trigger =>
        withClue(s"$action (${trigger.render}): ")(translated(focused, trigger) shouldBe chordEvents(action))
      }
    }

  it should "turn every editing or moving chord into nothing the editor would act on" in
    (HotkeyAction.values.toList.filterNot(kept)).foreach { action =>
      hotkeys.bindingsFor(action).foreach { trigger =>
        val event = translated(focused, trigger)
        withClue(s"$action (${trigger.render}) became $event: ") {
          event should not be chordEvents(action)
          event should not be a[GlobalAppEvent]
          event should not be a[RunCommand]
          event should not be Undo
          event should not be Redo
          val result = NoticePromptComponent().processEvent(event, focused)
          result shouldBe ComponentResult.NoChange
          result.bubbles shouldBe false
        }
      }
    }

  it should "ignore a command the user bound to a chord, other than the focus command" in {
    val event = translated(focused, userCommandChord)

    event should not be RunCommand("toggle-line-comment")
    NoticePromptComponent().processEvent(event, focused) shouldBe ComponentResult.NoChange
  }

  it should "ignore every default command binding" in
    hotkeys.commandBindings.foreach { (commandId, triggers) =>
      triggers.foreach { trigger =>
        withClue(s"$commandId (${trigger.render}): ")(translated(focused, trigger) should not be RunCommand(commandId))
      }
    }

  "A question that is shown but not focused" should "leave every chord to the editor as before" in
    HotkeyAction.values.toList.foreach { action =>
      hotkeys.bindingsFor(action).foreach { trigger =>
        withClue(s"$action (${trigger.render}): ")(translated(unfocused, trigger) shouldBe chordEvents(action))
      }
    }
