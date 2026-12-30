package com.serenity.state.manager

import cats.effect.IO
import com.serenity.state.components.ComponentResult
import com.serenity.state.models.AppState
import com.serenity.state.reducers.{AppEffect, ReducerResult}

/** What a component result asks of the pipeline, flattened into the order it runs. */
private[manager] enum ComponentStep:
  case Pure(change: AppState => AppState)

  /** Commits the reducer's result, then runs its effects, as a reducer update always has: a commit point. */
  case Reduce(result: ReducerResult)

  /** Commits the state built so far, then runs `run`, which reads the committed state: a commit point. */
  case After(run: IO[Unit])

  /** Steps decided from the state built so far, once the steps before them have run. */
  case Then(next: AppState => List[ComponentStep])

private[manager] object ComponentSteps:
  import ComponentStep.*

  /** The model a stretch of steps commits, the effects to run after it, and the steps left for the next stretch. */
  final case class Segment(commit: Model, effects: List[AppEffect], after: Option[IO[Unit]], rest: List[ComponentStep])

  def of(
    result: ComponentResult,
    dismissed: AppState => AppState,
    execute: ComponentResult.ExecuteCommand => IO[Unit]
  ): List[ComponentStep] =
    result match
      case ComponentResult.NoChange | ComponentResult.Unhandled => Nil
      case ComponentResult.StateChange(update)                  => List(Pure(update))
      case ComponentResult.ReducerUpdate(reduced)               => List(Reduce(reduced))
      case ComponentResult.FocusTransfer(focus) =>
        List(Pure(state => state.copy(persisted = state.persisted.copy(focus = focus))))
      case ComponentResult.Dismiss                 => List(Pure(dismissed))
      case command: ComponentResult.ExecuteCommand => List(After(execute(command)))
      case ComponentResult.Composite(results)      => results.flatMap(of(_, dismissed, execute))

  /** Runs `steps` over `model` up to the first commit point, or to the end. A reducer update replaces the state built
    * before it, as committing its result over the committed state always has.
    */
  def segment(model: Model, steps: List[ComponentStep]): Segment =
    @annotation.tailrec
    def go(running: AppState, remaining: List[ComponentStep]): Segment =
      remaining match
        case Nil                  => Segment(model.copy(app = running), Nil, None, Nil)
        case Pure(change) :: rest => go(change(running), rest)
        case Then(next) :: rest   => go(running, next(running) ++ rest)
        case Reduce(reduced) :: rest =>
          Segment(
            EventPipelineTransitions.committed(model, reduced),
            reduced.effects.filterNot(ModelCommit.isModelEffect),
            None,
            rest
          )
        case After(run) :: rest => Segment(model.copy(app = running), Nil, Some(run), rest)
    go(model.app, steps)
