package com.serenity.state.manager

import cats.effect.IO
import com.serenity.state.models.AppState

/** A spec's own state write, made on the dispatcher as every production write is (#3240). */
extension (operations: StateManagerOperationBoundary)
  def commitOnDispatcher(newState: AppState, fallbackState: AppState): IO[Unit] =
    operations.dispatch(operations.modelCommit.commitState(newState, fallbackState))
