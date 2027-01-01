package com.serenity.ui.sdl

import cats.effect.IO
import com.serenity.config.SummonConfig
import com.serenity.input.{AltTap, InputRouter, ModifierTapDetector, ModifierTapState, PendingInput, SummonChordTracker}
import com.serenity.keystroke.events.{
  ChromeSummonLocked,
  ChromeSummonPressed,
  ChromeSummonReleased,
  CursorPeekModifierPressed,
  CursorPeekModifierReleased,
  CursorPeekOtherKeyPressed,
  Event,
  MenuBarAltHeld,
  MenuBarAltTapped
}
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}

/** What the keys mean by being held or tapped rather than typed, through the detectors the Swing handler and the
  * terminal use: a modifier tapped twice, and the chord that summons chrome while it is held.
  *
  * A release settles the summon chord at once, with none of Swing's timer: SDL marks a held key's repeats and reports
  * no release for them, on X11 by asking for detectable auto-repeat.
  *
  * With a menu bar drawn in the window, Alt on its own is the bar's too: held, it underlines the bar's letters, and
  * tapped, it opens the first menu or closes the open one.
  */
final private[sdl] case class SdlKeyGestures(
    taps: ModifierTapState,
    summon: SummonChordTracker.State,
    altTap: AltTap.State = AltTap.State.Idle,
    altHeld: Boolean = false
):
  import SdlKeyGestures.*

  /** One key event at `atMillis`. A `consumed` press is the chord's, so it is neither typed nor a hotkey. */
  def key(event: SdlEvent.Key, atMillis: Long, settings: Settings): Step =
    val step = if event.down then pressed(event, atMillis, settings) else released(event, atMillis, settings)
    val (next, menuInput) = step.next.menuBarKey(event, settings)
    step.copy(next = next, inputs = step.inputs ++ menuInput)

  /** A button pressed while Alt is down makes Alt's release no tap. */
  def pointerPressed: SdlKeyGestures = copy(altTap = AltTap.State.Idle)

  /** Whether the text SDL sent for the last key is the chord's, and is to be dropped. */
  def typed: (SdlKeyGestures, Boolean) =
    val (next, swallowed) = SummonChordTracker.typed(summon)
    (copy(summon = next), swallowed)

  /** Ends everything held: the releases may never arrive. */
  def focusLost: (SdlKeyGestures, List[PendingInput]) =
    (Idle, summoned(SummonChordTracker.reset(summon)) ++ Option.when(altHeld)(altLetGo))

  private def menuBarKey(event: SdlEvent.Key, settings: Settings): (SdlKeyGestures, List[PendingInput]) =
    if !settings.menuBar() then (this, Nil)
    else
      (event.down, SdlKeyTranslation.modifierOf(event.key)) match
        case (true, Some(Modifier.Alt)) =>
          val alone    = (SdlKeyTranslation.modifierSet(event.modifiers) - Modifier.Alt).isEmpty
          val (tap, _) = AltTap.step(altTap, AltTap.Input.AltDown(alone))
          val holding  = alone && !altHeld
          (
            copy(altTap = tap, altHeld = altHeld || alone),
            Option.when(holding)(PendingInput.Ready(MenuBarAltHeld(true))).toList
          )
        case (true, _) => (copy(altTap = AltTap.step(altTap, AltTap.Input.OtherDown)._1), Nil)
        case (false, Some(Modifier.Alt)) =>
          val (_, tapped) = AltTap.step(altTap, AltTap.Input.AltUp)
          (
            copy(altTap = AltTap.State.Idle, altHeld = false),
            Option.when(altHeld)(altLetGo).toList ++ Option.when(tapped)(PendingInput.Ready(MenuBarAltTapped))
          )
        case (false, _) => (this, Nil)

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
      copy(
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

  /** Read as each key arrives, so a changed config counts from the next one. `menuBar` is whether the window draws a
    * menu bar of its own now, for Alt to show and open.
    */
  final case class Settings(
      summon: () => SummonConfig,
      cursorPeek: () => Boolean,
      menuBar: () => Boolean = () => false
  ):

    def peek(signal: Event): List[PendingInput] =
      Option.when(cursorPeek())(PendingInput.Ready(signal)).toList

  object Settings:

    def of(router: InputRouter[IO, ?]): Settings =
      Settings(() => router.summonConfig, () => router.cursorPeekEnabled, () => router.menuBarKeysEnabled)

  /** Named by SDL's key code, as Swing names it by its `VK_` code: the chord follows the layout's letters, and a
    * virtual keyboard may give every key the same scancode.
    */
  private def rawKey(key: Int): SummonChordTracker.RawKey =
    SummonChordTracker.RawKey(key, SdlKeyTranslation.symbolOf(key))

  private val altLetGo: PendingInput = PendingInput.Ready(MenuBarAltHeld(false))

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
