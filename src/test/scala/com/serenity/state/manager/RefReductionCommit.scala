package com.serenity.state.manager

import cats.effect.{IO, Ref}
import com.serenity.state.models.AppState
import com.serenity.state.reducers.ReducerResult

/** Reductions applied straight to a harness's state ref: the result's state, with no validation or effects. */
final private[manager] class RefReductionCommit(state: Ref[IO, AppState]) extends ReductionCommit:

  def commitReduction[A](reduce: AppState => (ReducerResult, A)): IO[A] =
    state.modify { current =>
      val (result, value) = reduce(current)
      (result.state, value)
    }
