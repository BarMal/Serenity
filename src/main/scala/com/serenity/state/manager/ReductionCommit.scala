package com.serenity.state.manager

import cats.effect.IO
import com.serenity.state.models.AppState
import com.serenity.state.reducers.ReducerResult

/** Commits a reducer run on the state current at the write (#3240), so a write that landed since the caller last read
  * the state is kept. A result that leaves the state as it was and emits nothing commits nothing.
  */
private[manager] trait ReductionCommit:
  def commitReduction[A](reduce: AppState => (ReducerResult, A)): IO[A]

  final def commitReduced(reduce: AppState => ReducerResult): IO[Unit] = commitReduction(state => (reduce(state), ()))
