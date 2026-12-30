package com.serenity.input

/** Tells a tap of Alt on its own from Alt used as a modifier, so a shortcut such as Alt+F neither shows nor hides the
  * menu bar. A tap is Alt pressed and released with nothing in between: no other key, no click.
  */
object AltTap:

  enum Input:
    /** `alone` is false when another modifier was already held, as it is for AltGr on Windows (Ctrl+Alt). */
    case AltDown(alone: Boolean)
    case OtherDown
    case AltUp

  final case class State(armed: Boolean)

  object State:
    val Idle: State = State(armed = false)

  /** The next state, and whether this input completed a tap. Holding Alt auto-repeats its press, which stays armed. */
  def step(state: State, input: Input): (State, Boolean) =
    input match
      case Input.AltDown(alone) => (State(armed = alone), false)
      case Input.OtherDown      => (State.Idle, false)
      case Input.AltUp          => (State.Idle, state.armed)
