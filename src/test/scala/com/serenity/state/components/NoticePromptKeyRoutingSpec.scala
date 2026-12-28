package com.serenity.state.components

import com.serenity.config.{AppConfig, HotkeyAction, HotkeyConfig}
import com.serenity.input.FocusedInputTranslator
import com.serenity.keystroke.events.{Event, RunCommand, ToggleCommandRunner}
import com.serenity.keystroke.{InputKey, KeyStrokeInfo}
import com.serenity.lsp.LspEffect
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, LspQueueEffect, NoticeReducer}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A question notice is answered by the keys the app actually delivers to it: what `FocusedInputTranslator` makes of a
  * physical key while the question has focus, handed to the component the focus routes to. `NoticePromptComponentSpec`
  * feeds the component editor-vocabulary events directly, which skips the translation step.
  */
class NoticePromptKeyRoutingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val promptId = NoticePromptId(3)

  private val unfocused: AppState =
    NoticeReducer.shown(
      AppState.initial,
      Notice(
        NoticeLevel.Info,
        "Scala language server: New sbt workspace detected, would you like to import the build?",
        prompt = Some(NoticePrompt(promptId, List("Import build", "Not now")))
      ),
      0L
    )

  // Focused without the highlight the focus command adds, so the assertions below keep starting from "nothing
  // highlighted" as they did when a question took focus on appearing.
  private val asked: AppState = unfocused.pushFocus(Focus.Surface(unfocused.runtime.uiSurfaces.last.id))

  private def key(inputKey: InputKey): KeyStrokeInfo = KeyStrokeInfo(inputKey, None, Set.empty)

  private def deliveredTo(state: AppState, stroke: KeyStrokeInfo): ComponentResult =
    NoticePromptComponent().processEvent(FocusedInputTranslator.forState(state).translate(stroke), state)

  private def highlight(state: AppState): Option[Int] =
    NoticeReducer.visible(state).flatMap(_.prompt).headOption.flatMap(_.highlighted)

  private def stateAfter(state: AppState, stroke: KeyStrokeInfo): AppState =
    deliveredTo(state, stroke) match
      case ComponentResult.StateChange(update) => update(state)
      case other                               => fail(s"expected the highlight to move, got $other")

  "A focused question notice" should "move its highlight on the Right arrow key" in {
    highlight(stateAfter(asked, key(InputKey.ArrowRight))) shouldBe Some(0)
  }

  it should "move its highlight on the Left arrow key" in {
    highlight(stateAfter(asked, key(InputKey.ArrowLeft))) shouldBe Some(1)
  }

  it should "answer with the highlighted action on the Enter key" in {
    val onFirst = stateAfter(asked, key(InputKey.ArrowRight))

    deliveredTo(onFirst, key(InputKey.Enter)) match
      case ComponentResult.ReducerUpdate(reduced) =>
        reduced.effects shouldBe List(
          AppEffect.LspQueue(LspQueueEffect.Enqueue(LspEffect.MessageRequestAnswered(promptId, Some(0))))
        )
      case other => fail(s"expected an answer, got $other")
  }

  it should "dismiss itself on the Escape key, telling its asker nobody chose" in {
    deliveredTo(asked, key(InputKey.Escape)) match
      case ComponentResult.ReducerUpdate(reduced) =>
        reduced.effects shouldBe List(
          AppEffect.LspQueue(LspQueueEffect.Enqueue(LspEffect.MessageRequestAnswered(promptId, None)))
        )
      case other => fail(s"expected a dismissal, got $other")
  }

  private val focusedByCommand: AppState = NoticeReducer.focusToggled(unfocused)

  private def swallowed(state: AppState, stroke: KeyStrokeInfo): Unit =
    val result = deliveredTo(state, stroke)
    withClue(s"$stroke: ")(result.bubbles shouldBe false)
    result shouldBe ComponentResult.NoChange

  it should "swallow printable keys, so nothing typed reaches the editor" in
    List('a', 'x', ' ', '1').foreach(char =>
      swallowed(focusedByCommand, KeyStrokeInfo(InputKey.Character, Some(char), Set.empty))
    )

  it should "swallow the editing and navigation keys the editor would act on" in
    List(
      InputKey.Backspace,
      InputKey.Delete,
      InputKey.PageUp,
      InputKey.PageDown,
      InputKey.Home,
      InputKey.End
    ).foreach(inputKey => swallowed(focusedByCommand, key(inputKey)))

  it should "answer with the first action on Enter straight after being focused" in {
    deliveredTo(focusedByCommand, key(InputKey.Enter)) match
      case ComponentResult.ReducerUpdate(reduced) =>
        reduced.effects shouldBe List(
          AppEffect.LspQueue(LspQueueEffect.Enqueue(LspEffect.MessageRequestAnswered(promptId, Some(0))))
        )
      case other => fail(s"expected an answer, got $other")
  }

  it should "still turn F6 into the command that leaves focus" in {
    val translated: Event = FocusedInputTranslator.forState(focusedByCommand).translate(key(InputKey.F6))

    translated shouldBe RunCommand("focus-notice")
  }

  // The palette's chord is Ctrl+P on Linux and Windows and Cmd+P on macOS, so it is read from each keymap.
  List("Linux", "Windows 11", "Mac OS X").foreach { osName =>
    it should s"still turn the command palette's own chord into the command palette, a global chord, on $osName's keymap" in {
      val keymap = HotkeyConfig.forOs(osName)
      val chord = keymap.bindings
        .getOrElse(HotkeyAction.ToggleCommandRunner, Nil)
        .headOption
        .getOrElse(fail(s"$osName's keymap binds no command palette chord"))
      val translators = FocusedInputTranslator.TranslatorSet.forConfig(AppConfig.default.withHotkeyConfig(keymap))

      FocusedInputTranslator
        .forState(focusedByCommand, translators)
        .translate(KeyStrokeInfo(chord.keyType, chord.character, chord.modifiers)) shouldBe ToggleCommandRunner
    }
  }
