package com.serenity.state.manager

import cats.effect.IO
import com.serenity.state.models.AppState

/** How the document analysis posts what it found: `post` queues a result; `committed` waits for it to be applied and
  * gives the state it left, so the analysis can tell whether its preview landed or a key beat it there.
  */
final private[manager] case class AnalysisPosting(
    post: EffectResult => IO[Unit],
    committed: EffectResult => IO[AppState]
)

private[manager] object AnalysisPosting:

  def through(dispatcher: StateManagerDispatcher, modelCommit: ModelCommit): AnalysisPosting =
    AnalysisPosting(
      result => dispatcher.post(modelCommit.applyResult(result, _ => IO.unit)),
      result => dispatcher.submit(modelCommit.applyResult(result, _ => IO.unit) >> modelCommit.currentState)
    )
