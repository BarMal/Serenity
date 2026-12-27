package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.{DeleteBackward, InsertChar}
import com.serenity.state.manager.StateManager
import com.serenity.state.models.AppState

private[perf] object TypingTransition:

  /** One keystroke into a buffer the previous keystroke already modified. The first keystroke after a save also flips
    * the dirty marker of the tab and header, which presents the whole window once; typing a frame after frame never
    * does, so a benchmark alternating clean and modified would time that exception every frame.
    */
  def of(stateManager: StateManager)(using IORuntime): (AppState, AppState) =
    stateManager.applyEvent(InsertChar('x')).unsafeRunSync()
    val before = stateManager.getCurrentState.unsafeRunSync()
    stateManager.applyEvent(InsertChar('y')).unsafeRunSync()
    (before, stateManager.getCurrentState.unsafeRunSync())

  /** As [[of]], and then the key taken back with Backspace: the state before the key, after it, and after the deletion,
    * whose text, caret and diagnostics stand where the first's do. Each is committed as typing commits it, so the
    * deletion carries what it moves, as a writer's does; a frame stepping straight back to the state before the key
    * would compare two states no edit joins.
    */
  def typedAndDeleted(stateManager: StateManager)(using IORuntime): (AppState, AppState, AppState) =
    val (before, typed) = of(stateManager)
    stateManager.applyEvent(DeleteBackward).unsafeRunSync()
    (before, typed, stateManager.getCurrentState.unsafeRunSync())
