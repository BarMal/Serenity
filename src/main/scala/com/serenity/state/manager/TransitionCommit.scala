package com.serenity.state.manager

import cats.effect.IO
import com.serenity.state.models.AppState

/** The writes that apply a transition to the state current at the write (#3240): see `ModelCommit.commitTransition`. */
private[manager] trait TransitionCommit:
  def commitTransition(transition: AppState => AppState): IO[Unit]
  def commitTransitionReturning[A](transition: AppState => (AppState, A)): IO[A]
