package com.serenity.state.manager

import cats.effect.{IO, Ref}
import cats.syntax.foldable.*
import com.serenity.state.models.AppState
import com.serenity.state.reducers.{AppEffect, UndoEffect}
import com.serenity.state.undo.UndoState
import com.serenity.ui.layout.WrappedLineCache

/** The one holder of the model `Ref` (#1697): capabilities read the model through it and change it only through its
  * writes. Every app-state write is validated by `StateManagerOperationBoundary.prepareCommit`, and a write that leaves
  * the app state the very instance already committed runs neither validation nor follow-up work (#1845).
  *
  * Transitions run inside `Ref.modify`, which may retry them, so they must be pure. A write that replaces the app state
  * with one its caller built earlier (`commitState`, `commitValidated`) must run on the dispatcher, where nothing else
  * can land between that read and this write; `guard` checks it (#3240).
  */
final private[manager] class ModelCommit(
    modelRef: Ref[IO, Model],
    operations: StateManagerOperationBoundary,
    wrapCache: WrappedLineCache,
    guard: CommitGuard
) extends TransitionCommit:

  def model: IO[Model] = modelRef.get

  def currentState: IO[AppState] = modelRef.get.map(_.app)

  /** Commits the model `transition` returns (`None` leaves the model untouched). A rejected app state rejects the whole
    * transition: no part of the model changes.
    */
  def updateValidated(transition: Model => Option[Model]): IO[Unit] =
    commit(current => transition(current).map(next => (next, current.app)))

  /** [[updateValidated]] for a transition that also yields a value, handed back whether or not the model changed. */
  def updateValidatedReturning[A](transition: Model => (Option[Model], A)): IO[A] =
    modelRef.flatModify { current =>
      val (next, value)     = transition(current)
      val (model, followUp) = outcome(current, next.map((_, current.app)), None)
      (model, followUp.as(value))
    }

  /** [[updateValidated]] for a transition that can leave a viewport waiting for its caret (an undo or redo restoring a
    * snapshot taken mid typed run). The measuring placement runs here, outside `Ref.modify`, which may retry what it is
    * given; if the model moved on meanwhile, the whole transition is read and placed again.
    */
  def updateValidatedPlaced(transition: Model => Option[Model]): IO[Unit] =
    modelRef.get.flatMap { seen =>
      transition(seen).fold(IO.unit) { transitioned =>
        val placed =
          transitioned.copy(app = ViewportResolution.resolve(transitioned.app, wrapCache, Some(operations.placements)))
        committed(current => Option.when(current eq seen)((placed, current.app)))
          .flatMap(applied => IO.unlessA(applied)(updateValidatedPlaced(transition)))
      }
    }

  /** Commits the model `transition` returns. A rejected app state restores `fallbackState` and leaves the other parts
    * of the model as they were.
    */
  def commitValidated(fallbackState: AppState)(transition: Model => Model): IO[Unit] =
    guard.check >> commit(current => Some((transition(current), fallbackState)))

  /** Commits the model `transition` returns for the model current at the write, whose app state was already prepared
    * for commit over the `AppState` it hands back alongside -- as each key of a typed run is when it is stepped -- and
    * hands back the commit's follow-up work (see `StateManagerOperationBoundary.afterCommit`) instead of running it,
    * for a caller that runs it once what it has committed is on its way to the screen. The fix-ups that compare against
    * the state before the commit read that prepared-over state, so a change they already made (diagnostics carried over
    * an edit) is not made a second time. A rejected result leaves the state as it was.
    */
  def commitPreparedTransition(transition: Model => (Model, AppState)): IO[IO[Unit]] =
    modelRef
      .flatModify { current =>
        val (next, preparedOver) = transition(current)
        val (model, followUps)   = outcome(current, Some((next, current.app)), Some(preparedOver))
        (model, IO.pure(followUps.void))
      }

  /** Commits `newState` as the app state, or restores `fallbackState` if it is rejected. Both were built before the
    * write, so anything committed since is overwritten: only for a state that came out of an IO step, which cannot run
    * inside the write. Prefer [[commitTransition]].
    */
  def commitState(newState: AppState, fallbackState: AppState): IO[Unit] =
    commitValidated(fallbackState)(_.copy(app = newState))

  /** Commits `transition` applied to the app state current at the write, so nothing committed since a caller last read
    * the state is lost; a rejected result leaves the state as it was. `transition` may be retried, so it must be pure.
    */
  def commitTransition(transition: AppState => AppState): IO[Unit] =
    commit(current => Some((current.copy(app = transition(current.app)), current.app)))

  /** [[commitTransition]] for a transition that also yields a value, such as the id of a pane it inserts. */
  def commitTransitionReturning[A](transition: AppState => (AppState, A)): IO[A] =
    modelRef.flatModify { current =>
      val (next, value)     = transition(current.app)
      val (model, followUp) = outcome(current, Some((current.copy(app = next), current.app)), None)
      (model, followUp.as(value))
    }

  /** Applies `result` if it is still current, then runs `onApplied` with the committed state and hands
    * `interpretEffect` every effect its transition emitted, in order, except the model-only ones (buffer animations,
    * undo bookkeeping): `ModelCommit.applyModelEffects` folds those into the model in this same write, the same pattern
    * `EventPipelineTransitions.committed` uses for every other message, so an effect result's state and the undo
    * boundary it declares (e.g. a project-task result re-pinning the Terminal panel) commit atomically -- a rejected
    * result, or a crash between computing and committing, can never leave one landed without the other. Runs on the
    * dispatcher: a lane job reaches it through `StateManagerOperationBoundary.dispatch`.
    */
  def applyResult(
    result: EffectResult,
    onApplied: AppState => IO[Unit],
    interpretEffect: AppEffect => IO[Unit] = _ => IO.unit
  ): IO[Unit] =
    modelRef.flatModify { current =>
      val reduced = EffectResult.reduce(current.app, result, wrapCache = wrapCache)
      if (reduced.state eq current.app) && reduced.effects.isEmpty then (current, IO.unit)
      else
        val next = ModelCommit.settled(
          current.app,
          ModelCommit.applyModelEffects(current.copy(app = reduced.state), reduced.effects),
          wrapCache
        )
        StateManagerOperationBoundary.prepareCommit(next.app, current.app) match
          case Right(committed) =>
            (
              next.copy(app = committed),
              operations.afterCommit(current.app, committed) >> operations.afterModeChange(current.app, committed) >>
                onApplied(committed) >>
                reduced.effects.filterNot(ModelCommit.isModelEffect).traverse_(interpretEffect)
            )
          case Left(errors) => (current, operations.logRejectedCommit(errors))
    }

  // Undo history is not app state: `AppStateValidation` has nothing to check in them.
  def updateUndo(update: UndoState => UndoState): IO[Unit] =
    modelRef.update(current => current.copy(undo = update(current.undo)))

  private def commit(transition: Model => Option[(Model, AppState)]): IO[Unit] =
    committed(transition).void

  /** Whether `transition` returned a model, so a caller that offered it a stale one knows to offer a fresh one. */
  private def committed(transition: Model => Option[(Model, AppState)]): IO[Boolean] =
    modelRef.flatModify(current => outcome(current, transition(current), None))

  /** The model a transition leaves, and the follow-up work of committing it. The commit is prepared over
    * `preparedOver`, or else over the fallback state.
    */
  private def outcome(
    current: Model,
    transitioned: Option[(Model, AppState)],
    preparedOver: Option[AppState]
  ): (Model, IO[Boolean]) =
    transitioned match
      case None                                       => (current, IO.pure(false))
      case Some((next, _)) if next.app eq current.app => (next.copy(commits = current.commits), IO.pure(true))
      case Some((transitioned, fallbackState)) =>
        val next = ModelCommit.settled(current.app, transitioned, wrapCache)
        StateManagerOperationBoundary.prepareCommit(next.app, preparedOver.getOrElse(fallbackState)) match
          case Right(committedState) =>
            (
              next.copy(app = committedState, commits = current.commits + 1),
              (operations.afterCommit(fallbackState, committedState) >>
                operations.afterModeChange(current.app, committedState)).as(true)
            )
          case Left(errors) =>
            (current.copy(app = fallbackState), operations.logRejectedCommit(errors).as(true))

private[manager] object ModelCommit:

  /** What every commit settles in the state itself: the buffers it closes, the code tooling a mode change leaves, and
    * the drawn menu bar's titles.
    */
  def settled(previous: AppState, next: Model, wrapCache: WrappedLineCache): Model =
    val retained = ClosedBufferRetention.forgetting(previous, next)
    MenuBarTitles.settled(previous, modeSettled(previous, retained, wrapCache))

  private def modeSettled(previous: AppState, retained: Model, wrapCache: WrappedLineCache): Model =
    ModeTransition.settled(
      previous,
      retained.copy(app =
        OffscreenCursorSurfacesPolicy.settled(
          previous,
          PaneSizeSettled.settled(previous, retained.app, wrapCache),
          wrapCache
        )
      )
    )

  /** Folds the reducer effects that only change the model itself -- undo bookkeeping -- into `model`, so they commit in
    * the same write as the state they came with. Every other effect is left to the effect interpreter, in order.
    */
  def applyModelEffects(model: Model, effects: List[AppEffect]): Model =
    effects.foldLeft(model) {
      case (current, AppEffect.Undo(UndoEffect.RecordBoundary(entry, grouping))) =>
        UndoRecording.recorded(current, entry, grouping)
      case (current, _) => current
    }

  def isModelEffect(effect: AppEffect): Boolean =
    effect match
      case AppEffect.Undo(_) => true
      case _                 => false
