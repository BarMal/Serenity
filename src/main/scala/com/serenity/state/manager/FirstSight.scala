package com.serenity.state.manager

import scala.concurrent.duration.Duration

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.AppState

/** A document just opened is first checked once a frame showing it is on screen, so the check does not share the
  * machine with the frame the writer is waiting for; with no frame by the analysis debounce it is checked then, as it
  * would have been before (#3225). A document typed into meanwhile is left to the check its typing scheduled.
  */
final private[manager] class FirstSight(current: => IO[AppState]):

  /** Which model is on screen, as the render loop reports it. */
  val presentation: FramePresentation = FramePresentation.unsafe()

  def thenRun(model: Model, job: IO[Unit]): IO[Unit] =
    if SpellChecker.awaitsFirstCheck(model.app) then
      presentation.awaitPresented(model.commits, model.app.persisted.config.analysisDebounce) >>
        IO.defer(current).flatMap(now => job.whenA(SpellChecker.awaitsFirstCheck(now)))
    else job

private[manager] object FirstSight:

  /** The analysis lane's debounce for `state`, run at once when a document just opened awaits its first check: the
    * check itself then waits for the frame showing it, in [[FirstSight.thenRun]].
    */
  def analysisEffect(state: AppState): DebouncedEffect =
    val debounced = DebouncedEffects.documentAnalysis(state.persisted.config.analysisDebounce)
    if SpellChecker.awaitsFirstCheck(state) then debounced.copy(delay = Duration.Zero) else debounced
