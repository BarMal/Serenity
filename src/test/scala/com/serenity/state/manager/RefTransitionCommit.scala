package com.serenity.state.manager

import cats.effect.{IO, Ref}
import com.serenity.state.models.AppState

/** Transitions applied straight to a harness's state ref, with no validation or follow-up work. */
final private[manager] class RefTransitionCommit(state: Ref[IO, AppState]) extends TransitionCommit:
  def commitTransition(transition: AppState => AppState): IO[Unit]               = state.update(transition)
  def commitTransitionReturning[A](transition: AppState => (AppState, A)): IO[A] = state.modify(transition)
