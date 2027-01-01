package com.serenity.ui.sdl

import com.serenity.input.{PendingInput, WheelAxis, WheelScrollAccumulator, WheelScrollState}
import com.serenity.keystroke.events.{
  Event,
  ImeEvent,
  MouseButton,
  MouseClick,
  MouseDrag,
  MouseMove,
  MousePress,
  MouseRenderMetrics,
  MouseWheel,
  ScrollLeft,
  ScrollRight
}
import com.serenity.ui.layout.CellMetrics

/** What the Swing handler makes of a window's input, made from SDL's events: keys and text through
  * [[SdlKeyTranslation]], and the mouse, wheel and focus here. Coordinates come out in logical pixels, as Swing's are.
  *
  * A block-scroll wheel (a page per notch) has no SDL counterpart, so every notch is `wheelScrollLines`. SDL reports
  * the wheel's direction already as the desktop applies it, so a "flipped" wheel is not turned back.
  */
object SdlInputTranslation:

  /** What the translation reads of the window as it goes: the current metrics, not those of when it was built. */
  final case class Settings(
      metrics: () => CellMetrics,
      uiMetrics: () => CellMetrics,
      wheelScrollLines: () => Int,
      gestures: SdlKeyGestures.Settings,
      units: () => WindowUnits = () => WindowUnits.Logical
  )

  /** What has to carry from one event to the next: the held button, whether it has dragged, whether Shift is held
    * (SDL's pointer events do not say), the wheel rotation not yet worth a notch, what an input method is composing,
    * and the keys held or tapped.
    */
  final case class State(
      heldButton: Option[MouseButton],
      dragged: Boolean,
      shiftDown: Boolean,
      wheel: WheelScrollState,
      composition: SdlComposition = SdlComposition.Idle,
      gestures: SdlKeyGestures = SdlKeyGestures.Idle
  )

  object State:
    val initial: State = State(None, false, false, WheelScrollState.empty)

  def step(state: State, stamped: SdlEvent.Stamped, settings: Settings): (State, List[PendingInput]) =
    stamped.event match
      case SdlEvent.TextEditing(text, start, length) =>
        composed(state, SdlComposition.edited(state.composition, text, start, length))
      case SdlEvent.TextInput(text) =>
        SdlComposition
          .committed(state.composition, text)
          .fold(typed(state, stamped.event))((next, commit) => composed(state, (next, List(commit))))
      case _ =>
        val (settled, owed)  = settle(state)
        val (next, produced) = stepSettled(settled, stamped, settings)
        (next, owed ++ produced)

  /** What the input method's last events of a batch left open; see [[SdlComposition]]. */
  def settle(state: State): (State, List[PendingInput]) = composed(state, SdlComposition.settle(state.composition))

  private def composed(state: State, outcome: (SdlComposition, List[ImeEvent])): (State, List[PendingInput]) =
    (state.copy(composition = outcome._1), outcome._2.map(PendingInput.Ready(_)))

  private def stepSettled(state: State, stamped: SdlEvent.Stamped, settings: Settings): (State, List[PendingInput]) =
    stamped.event match
      case key: SdlEvent.Key =>
        val gesture = state.gestures.key(key, stamped.timestampNanos / NanosPerMilli, settings.gestures)
        (
          state.copy(shiftDown = shiftHeld(key.modifiers), gestures = gesture.next),
          gesture.inputs ++ (if gesture.consumed then Nil else keystrokes(key))
        )
      case SdlEvent.MouseMotion(x, y, _, _) =>
        motion(state, settings.units().pointer(x), settings.units().pointer(y), settings.metrics())
      case SdlEvent.MouseButton(true, which, clicks, x, y) =>
        val disarmed = state.copy(gestures = state.gestures.pointerPressed)
        press(
          disarmed,
          buttonOf(which),
          clicks,
          settings.units().pointer(x),
          settings.units().pointer(y),
          settings.metrics()
        )
      case SdlEvent.MouseButton(false, which, clicks, x, y) =>
        release(state, buttonOf(which), clicks, settings.units().pointer(x), settings.units().pointer(y), settings)
      case SdlEvent.MouseWheel(x, y, _, _, mouseX, mouseY, _) =>
        wheel(state, x, y, settings.units().pointer(mouseX), settings.units().pointer(mouseY), settings)
      case SdlEvent.Window(SdlEvent.WindowKind.FocusLost, _, _) =>
        val (idle, ended) = state.gestures.focusLost
        (
          State.initial.copy(wheel = state.wheel, gestures = idle),
          SdlComposition.abandoned(state.composition).map(PendingInput.Ready(_)) ++ ended
        )
      case _ =>
        (state, Nil)

  private val NanosPerMilli = 1_000_000L

  private def typed(state: State, text: SdlEvent): (State, List[PendingInput]) =
    val (gestures, swallowed) = state.gestures.typed
    (state.copy(gestures = gestures), if swallowed then Nil else keystrokes(text))

  private def keystrokes(event: SdlEvent): List[PendingInput] =
    SdlKeyTranslation.keystrokes(event).map(PendingInput.Keystroke(_))

  private def ready(event: Event): List[PendingInput] = List(PendingInput.Ready(event))

  private def buttonOf(which: Int): MouseButton =
    which match
      case 1 => MouseButton.Primary
      case 2 => MouseButton.Middle
      case 3 => MouseButton.Secondary
      case _ => MouseButton.Other

  private val shiftBits: List[Int] = List("SDL_KMOD_LSHIFT", "SDL_KMOD_RSHIFT").map(SdlLayouts.keyModifier)

  private def shiftHeld(flags: Int): Boolean = shiftBits.exists(bit => (flags & bit) != 0)

  private def motion(state: State, x: Int, y: Int, metrics: CellMetrics): (State, List[PendingInput]) =
    state.heldButton match
      case Some(button) =>
        (
          state.copy(dragged = true),
          ready(
            MouseDrag(metrics.toCol(x), metrics.toRow(y), Some(x), Some(y), state.shiftDown, button)
          )
        )
      case None =>
        (state, ready(MouseMove(metrics.toCol(x), metrics.toRow(y), Some(x), Some(y), state.shiftDown)))

  private def press(state: State, button: MouseButton, clicks: Int, x: Int, y: Int, metrics: CellMetrics) =
    (
      state.copy(heldButton = Some(button), dragged = false),
      ready(MousePress(metrics.toCol(x), metrics.toRow(y), Some(x), Some(y), state.shiftDown, button, clicks))
    )

  /** A release is a click only for the button pressed and only if the pointer has not dragged since, as Swing's is. */
  private def release(
    state: State,
    button: MouseButton,
    clicks: Int,
    x: Int,
    y: Int,
    settings: Settings
  ): (State, List[PendingInput]) =
    if !state.heldButton.contains(button) then (state, Nil)
    else
      val released = state.copy(heldButton = None, dragged = false)
      if state.dragged then (released, Nil)
      else
        val metrics = settings.metrics()
        (
          released,
          ready(
            MouseClick(
              metrics.toCol(x),
              metrics.toRow(y),
              Some(x),
              Some(y),
              clicks,
              state.shiftDown,
              button,
              Some(MouseRenderMetrics(metrics, settings.uiMetrics()))
            )
          )
        )

  /** Up is negative lines, as in Swing, whose rotation is positive towards the user; SDL's `y` is positive away from
    * them. With Shift held the vertical wheel scrolls sideways, the convention Swing's handler uses too.
    */
  private def wheel(
    state: State,
    x: Float,
    y: Float,
    pointerX: Int,
    pointerY: Int,
    settings: Settings
  ): (State, List[PendingInput]) =
    val sideways                  = if state.shiftDown then x.toDouble - y.toDouble else x.toDouble
    val upright                   = if state.shiftDown then 0.0 else -y.toDouble
    val (afterVertical, vertical) = notches(state.wheel, WheelAxis.Vertical, upright)
    val (afterBoth, horizontal)   = notches(afterVertical, WheelAxis.Horizontal, sideways)
    val metrics                   = settings.metrics()
    val lines                     = settings.wheelScrollLines()

    val verticalEvents = vertical.toList.map { count =>
      PendingInput.Ready(
        MouseWheel(
          metrics.toCol(pointerX),
          metrics.toRow(pointerY),
          count * lines,
          Some(pointerX),
          Some(pointerY),
          state.shiftDown
        )
      )
    }
    val horizontalEvents = horizontal.toList.map { count =>
      val amount = math.abs(count) * lines
      PendingInput.Ready(if count > 0 then ScrollRight(amount) else ScrollLeft(amount))
    }
    (state.copy(wheel = afterBoth), verticalEvents ++ horizontalEvents)

  private def notches(carried: WheelScrollState, axis: WheelAxis, rotation: Double): (WheelScrollState, Option[Int]) =
    if rotation == 0.0 then (carried, None)
    else
      val step = WheelScrollAccumulator.accumulate(carried, axis, rotation)
      (step.state, Option.when(step.notches != 0)(step.notches))
