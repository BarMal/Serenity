package com.serenity.ui.sdl

import com.serenity.config.{ChromeElement, SummonConfig}
import com.serenity.input.PendingInput
import com.serenity.keystroke.events.{
  ChromeSummonLocked,
  ChromeSummonPressed,
  ChromeSummonReleased,
  CursorPeekModifierPressed,
  CursorPeekModifierReleased,
  CursorPeekOtherKeyPressed,
  Event
}
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import com.serenity.ui.layout.CellMetrics
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The keys that mean something by being held or tapped, held against the Swing handler's behaviour: a modifier tapped
  * twice, the summon chord, and the cursor-peek signals. SDL marks a held key's repeats and never sends a release for
  * one, so a release is final at once.
  */
class SdlKeyGesturesSpec extends AnyFlatSpec with Matchers:

  private val cells = CellMetrics(8, 16, 13)
  private val code  = (name: String) => SdlGolden(name).toInt

  private val alt      = code("SDL_KMOD_LALT")
  private val shift    = code("SDL_KMOD_LSHIFT")
  private val altShift = alt | shift

  private def run(
    summon: SummonConfig = SummonConfig(),
    cursorPeek: Boolean = false
  )(events: (Long, SdlEvent)*): List[PendingInput] =
    val settings = SdlInputTranslation.Settings(
      () => cells,
      () => cells,
      wheelScrollLines = () => 3,
      SdlKeyGestures.Settings(() => summon, () => cursorPeek)
    )
    events
      .foldLeft((SdlInputTranslation.State.initial, List.empty[PendingInput])) {
        case ((state, out), (atMillis, event)) =>
          val (next, produced) =
            SdlInputTranslation.step(state, SdlEvent.Stamped(event, atMillis * 1_000_000L), settings)
          (next, out ++ produced)
      }
      ._2

  private def down(key: Int, modifiers: Int = 0, repeat: Boolean = false): SdlEvent =
    SdlEvent.Key(down = true, repeat, scancode = 0, key, modifiers)

  private def up(key: Int, modifiers: Int = 0): SdlEvent =
    SdlEvent.Key(down = false, repeat = false, scancode = 0, key, modifiers)

  private val ctrl      = code("SDLK_LCTRL")
  private val rightCtrl = code("SDLK_RCTRL")
  private val altKey    = code("SDLK_LALT")

  private def bare(key: InputKey): PendingInput         = PendingInput.Keystroke(KeyStrokeInfo(key, None, Set.empty))
  private def ready(events: Event*): List[PendingInput] = events.toList.map(PendingInput.Ready(_))

  private val focusLost: SdlEvent = SdlEvent.Window(SdlEvent.WindowKind.FocusLost, 0, 0)

  "A modifier tapped twice" should "be one keystroke of that modifier alone" in {
    run()(0L -> down(ctrl), 40L -> up(ctrl), 120L -> down(ctrl)) shouldBe List(bare(InputKey.Ctrl))
    run()(0L -> down(altKey), 40L -> up(altKey), 120L -> down(altKey)) shouldBe List(bare(InputKey.Alt))
  }

  it should "count either key of a pair, as a hotkey does" in {
    run()(0L -> down(ctrl), 40L -> up(ctrl), 120L -> down(rightCtrl)) shouldBe List(bare(InputKey.Ctrl))
  }

  it should "say nothing when the taps are too far apart" in {
    run()(0L -> down(ctrl), 40L -> up(ctrl), 400L -> down(ctrl)) shouldBe Nil
  }

  it should "say nothing for one that is held and repeats" in {
    run()(0L -> down(ctrl), 50L -> down(ctrl, repeat = true), 90L -> down(ctrl, repeat = true)) shouldBe Nil
  }

  it should "say nothing when another key came between the taps" in {
    val z = 'z'.toInt
    run()(
      0L   -> down(ctrl),
      20L  -> down(z, code("SDL_KMOD_LCTRL")),
      40L  -> up(z),
      60L  -> up(ctrl),
      120L -> down(ctrl)
    ) shouldBe
      List(PendingInput.Keystroke(KeyStrokeInfo(InputKey.Character, Some('z'), Set(Modifier.Ctrl))))
  }

  it should "say nothing when the window lost the keyboard between the taps" in {
    run()(0L -> down(ctrl), 40L -> up(ctrl), 60L -> focusLost, 120L -> down(ctrl)) shouldBe Nil
  }

  "The summon chord" should "show its element while it is held, and end with the letter's release" in {
    val l = 'l'.toInt
    run()(0L -> down(l, altShift), 300L -> up(l, altShift)) shouldBe
      ready(ChromeSummonPressed(ChromeElement.LineNumbers), ChromeSummonReleased(ChromeElement.LineNumbers))
  }

  it should "stay shown while the letter repeats" in {
    val l = 'l'.toInt
    run()(
      0L   -> down(l, altShift),
      300L -> down(l, altShift, repeat = true),
      330L -> down(l, altShift, repeat = true)
    ) shouldBe
      ready(ChromeSummonPressed(ChromeElement.LineNumbers))
  }

  it should "end with the release of one of its modifiers" in {
    run()(0L -> down('s'.toInt, altShift), 300L -> up(altKey, shift)) shouldBe
      ready(ChromeSummonPressed(ChromeElement.StatusBar), ChromeSummonReleased(ChromeElement.StatusBar))
  }

  it should "end when the window loses the keyboard, since the release may never come" in {
    run()(0L -> down('s'.toInt, altShift), 300L -> focusLost) shouldBe
      ready(ChromeSummonPressed(ChromeElement.StatusBar), ChromeSummonReleased(ChromeElement.StatusBar))
  }

  it should "lock what it shows, and keep the lock key from typing" in {
    run()(0L -> down('t'.toInt, altShift), 100L -> down(' '.toInt, altShift), 101L -> SdlEvent.TextInput(" ")) shouldBe
      ready(ChromeSummonPressed(ChromeElement.TabStrip), ChromeSummonLocked)
  }

  it should "drop the character typed for it, and only that one" in {
    val l = 'l'.toInt
    run()(
      0L   -> down(l, altShift),
      1L   -> SdlEvent.TextInput("Ò"),
      100L -> up(l, altShift),
      200L -> SdlEvent.TextInput("x")
    ) shouldBe ready(
      ChromeSummonPressed(ChromeElement.LineNumbers),
      ChromeSummonReleased(ChromeElement.LineNumbers)
    ) :+ PendingInput.Keystroke(KeyStrokeInfo(InputKey.Character, Some('x'), Set.empty))
  }

  it should "follow the configured keys" in {
    val config =
      SummonConfig(modifiers = Set(Modifier.Ctrl, Modifier.Alt)).withLetter(ChromeElement.Scrollbar, Some('x'))
    val ctrlAlt = code("SDL_KMOD_LCTRL") | alt
    run(config)(0L -> down('x'.toInt, ctrlAlt)) shouldBe ready(ChromeSummonPressed(ChromeElement.Scrollbar))
    run(config)(0L -> down('l'.toInt, altShift)) shouldBe
      List(PendingInput.Keystroke(KeyStrokeInfo(InputKey.Character, Some('l'), Set(Modifier.Alt, Modifier.Shift))))
  }

  "The cursor-peek signals" should "be sent only while the prototype is on" in {
    val events = List(0L -> down(ctrl), 40L -> up(ctrl), 60L -> down(code("SDLK_ESCAPE")))
    val escape = bare(InputKey.Escape)
    run(cursorPeek = false)(events*) shouldBe List(escape)
    run(cursorPeek = true)(events*) shouldBe ready(
      CursorPeekModifierPressed(Modifier.Ctrl, 0L),
      CursorPeekModifierReleased(Modifier.Ctrl, 40L),
      CursorPeekOtherKeyPressed
    ) :+ escape
  }
