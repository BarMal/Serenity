package com.serenity.ui.sdl

import cats.effect.IO
import com.serenity.config.SummonConfig
import com.serenity.input.{InputRouter, ModifierTapDetector, ModifierTapState, PendingInput, SummonChordTracker}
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

/** What the keys mean by being held or tapped rather than typed, through the detectors the Swing handler and the
  * terminal use: a modifier tapped twice, and the chord that summons chrome while it is held.
  *
  * A release settles the summon chord at once, with none of Swing's timer: SDL marks a held key's repeats and reports
  * no release for them, on X11 by asking for detectable auto-repeat.
  */
final private[sdl] case class SdlKeyGestures(taps: ModifierTapState, summon: SummonChordTracker.State):
  import SdlKeyGestures.*

  /** One key event at `atMillis`. A `consumed` press is the chord's, so it is neither typed nor a hotkey. */
  def key(event: SdlEvent.Key, atMillis: Long, settings: Settings): Step =
    if event.down then pressed(event, atMillis, settings) else released(event, atMillis, settings)

  /** Whether the text SDL sent for the last key is the chord's, and is to be dropped. */
  def typed: (SdlKeyGestures, Boolean) =
    val (next, swallowed) = SummonChordTracker.typed(summon)
    (copy(summon = next), swallowed)

  /** Ends everything held: the releases may never arrive. */
  def focusLost: (SdlKeyGestures, List[PendingInput]) =
    (Idle, summoned(SummonChordTracker.reset(summon)))

  private def pressed(event: SdlEvent.Key, atMillis: Long, settings: Settings): Step =
    val modifiers = SdlKeyTranslation.modifierSet(event.modifiers)
    val chord     = SummonChordTracker.pressed(summon, settings.summon(), rawKey(event.key), modifiers, atMillis)
    val signalled = copy(summon = chord.state)
    if chord.consumed then Step(signalled, summoned(chord), consumed = true)
    else
      SdlKeyTranslation.modifierOf(event.key) match
        case Some(modifier) =>
          val (next, tapped) = ModifierTapDetector.modifierPressed(taps, modifier, atMillis) match
            case ModifierTapDetector.Outcome.Emit(state)    => (state, List(bare(modifier)))
            case ModifierTapDetector.Outcome.Pending(state) => (state, Nil)
          val peek = settings.peek(CursorPeekModifierPressed(modifier, atMillis))
          Step(signalled.copy(taps = next), summoned(chord) ++ tapped ++ peek, consumed = false)
        case None =>
          Step(
            signalled.copy(taps = ModifierTapDetector.otherKeyPressed(taps)),
            summoned(chord) ++ settings.peek(CursorPeekOtherKeyPressed),
            consumed = false
          )

  private def released(event: SdlEvent.Key, atMillis: Long, settings: Settings): Step =
    val ended    = SummonChordTracker.released(summon, settings.summon(), rawKey(event.key), atMillis)
    val settled  = SummonChordTracker.flushed(ended.state)
    val modifier = SdlKeyTranslation.modifierOf(event.key)
    Step(
      SdlKeyGestures(
        taps = modifier.fold(taps)(ModifierTapDetector.modifierReleased(taps, _, atMillis)),
        summon = settled.state
      ),
      summoned(ended) ++ summoned(settled) ++
        modifier.toList.flatMap(held => settings.peek(CursorPeekModifierReleased(held, atMillis))),
      consumed = false
    )

private[sdl] object SdlKeyGestures:

  val Idle: SdlKeyGestures = SdlKeyGestures(ModifierTapState.empty, SummonChordTracker.State.empty)

  final case class Step(next: SdlKeyGestures, inputs: List[PendingInput], consumed: Boolean)

  /** Read as each key arrives, so a changed config counts from the next one. */
  final case class Settings(summon: () => SummonConfig, cursorPeek: () => Boolean):

    def peek(signal: Event): List[PendingInput] =
      Option.when(cursorPeek())(PendingInput.Ready(signal)).toList

  object Settings:

    def of(router: InputRouter[IO, ?]): Settings =
      Settings(() => router.summonConfig, () => router.cursorPeekEnabled)

  /** Named by SDL's key code, as Swing names it by its `VK_` code: the chord follows the layout's letters, and a
    * virtual keyboard may give every key the same scancode.
    */
  private def rawKey(key: Int): SummonChordTracker.RawKey =
    SummonChordTracker.RawKey(key, SdlKeyTranslation.symbolOf(key))

  private def summoned(result: SummonChordTracker.Result): List[PendingInput] =
    result.signals.map {
      case SummonChordTracker.Signal.Held(element)     => PendingInput.Ready(ChromeSummonPressed(element))
      case SummonChordTracker.Signal.Released(element) => PendingInput.Ready(ChromeSummonReleased(element))
      case SummonChordTracker.Signal.Locked            => PendingInput.Ready(ChromeSummonLocked)
    }

  private def bare(modifier: Modifier): PendingInput =
    val key = modifier match
      case Modifier.Ctrl  => InputKey.Ctrl
      case Modifier.Alt   => InputKey.Alt
      case Modifier.Shift => InputKey.Shift
      case Modifier.Meta  => InputKey.Meta
    PendingInput.Keystroke(KeyStrokeInfo(key, None, Set.empty))
