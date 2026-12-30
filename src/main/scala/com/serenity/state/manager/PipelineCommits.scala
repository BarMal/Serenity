package com.serenity.state.manager

import cats.effect.IO
import cats.syntax.foldable.*
import com.serenity.command.Command
import com.serenity.rope.Balance
import com.serenity.state.components.ComponentResult
import com.serenity.state.models.{AppState, Focus}
import com.serenity.state.reducers.{AppEffect, ReducerResult}

/** How the event pipeline writes (#3240): every reducer it commits, and every component result it runs, is decided from
  * the state current at the write, so a write that landed since the event read the state is kept.
  */
final private[manager] class PipelineCommits(
    modelCommit: ModelCommit,
    interpretEffect: AppEffect => IO[Unit],
    interpretCommand: (Command, AppState) => IO[Unit]
)(using Balance)
    extends ReductionCommit:

  def commitReduction[A](reduce: AppState => (ReducerResult, A)): IO[A] =
    modelCommit
      .updateValidatedReturning { model =>
        val (result, value) = reduce(model.app)
        if (result.state eq model.app) && result.effects.isEmpty then (None, (Nil, value))
        else (Some(EventPipelineTransitions.committed(model, result)), (result.effects, value))
      }
      .flatMap((effects, value) => effects.filterNot(ModelCommit.isModelEffect).traverse_(interpretEffect).as(value))

  /** Runs a component result decided from the state current at the write, a stretch at a time (see [[runSteps]]). */
  def runComponent(process: AppState => ComponentResult): IO[Unit] =
    runSteps(current => componentSteps(process(current)))

  def componentSteps(result: ComponentResult): List[ComponentStep] =
    ComponentSteps.of(
      result,
      state => EventPipelineTransitions.dismissedToPriorFocus(dismissCurrentFocus(state)),
      // The command reads the committed state, so the one built so far commits (validated) first.
      execute => modelCommit.currentState.flatMap(interpretCommand(execute.command, _))
    )

  /** Runs `steps`, decided from the state current at the write, a stretch at a time. A stretch ends where a component
    * result has always committed -- a reducer update, or a command or other IO that reads the committed state -- and
    * commits in one write; the IO and the reducer's effects then run, and the next stretch starts from the state as
    * they left it. Only the first stretch is decided at the write: steps after a command were computed before it ran,
    * as they always were, so a reducer update among them still replaces the state with its precomputed one.
    */
  def runSteps(steps: AppState => List[ComponentStep]): IO[Unit] =
    modelCommit
      .updateValidatedReturning { model =>
        val stretch = ComponentSteps.segment(model, steps(model.app))
        (Some(stretch.commit), (stretch.effects, stretch.after, stretch.rest))
      }
      .flatMap { (effects, after, rest) =>
        effects.traverse_(interpretEffect) >> after.getOrElse(IO.unit) >> IO.whenA(rest.nonEmpty)(runSteps(_ => rest))
      }

  private def dismissCurrentFocus(state: AppState): AppState =
    state.persisted.focus match
      case Focus.Surface(surfaceId) =>
        state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == surfaceId)))
      case _ =>
        state
