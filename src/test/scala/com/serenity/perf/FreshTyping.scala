package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.InsertChar
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, StateManager}
import com.serenity.state.models.{AppState, Damage}

/** Keystrokes typed ahead into a session, each one into text no earlier one showed. */
private[perf] object FreshTyping:

  given Balance = Balance.default

  /** The states after each of `keystrokes` letters typed at the session's caret, after one first keystroke that makes
    * the buffer modified (see [[TypingTransition]]).
    */
  def statesOf(stateManager: StateManager, keystrokes: Int)(using IORuntime): Vector[AppState] =
    stateManager.applyEvent(InsertChar('x')).unsafeRunSync()
    BenchmarkFixtures
      .randomLetters(seed = 3102L)
      .take(keystrokes)
      .map { letter =>
        stateManager.applyEvent(InsertChar(letter)).unsafeRunSync()
        stateManager.getCurrentState.unsafeRunSync()
      }
      .toVector

  /** Each state with the damage from the one before it, round and round: the first follows the last. */
  def ring(states: Vector[AppState]): Iterator[(AppState, Damage)] =
    val previous = states.last +: states.init
    val steps    = previous.zip(states).map((before, after) => after -> DamageProducer.forTransition(before, after))
    Iterator.continually(steps).flatten
