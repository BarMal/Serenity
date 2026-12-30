package com.serenity.state.manager

import scala.concurrent.duration.FiniteDuration

import cats.effect.IO
import com.serenity.keystroke.events.Event
import com.serenity.state.models.AppState

/** The parts of applying a batch that a stage clock can time apart. */
enum ApplyStage:
  /** Reading an input as an event against the state the inputs before it left. */
  case Decode

  /** Stepping a typed key into a run, before the run is committed. */
  case TypedStep

  /** Applying any other event: its reducing and its commit together. */
  case Event

  /** Placing the viewport against the caret a run of typed keys left, before the run is committed. It wraps the edited
    * paragraph again, which the frame's layout then reads from the wrap cache.
    */
  case Placement

  /** Committing a run of typed keys. */
  case TypedCommit

/** Times each [[ApplyStage]] of a batch; the batch itself reads no clock. */
trait ApplyStages:
  def sync[A](stage: ApplyStage)(work: => A): A
  def io[A](stage: ApplyStage)(work: IO[A]): IO[A]

object ApplyStages:

  /** Times nothing. */
  val none: ApplyStages = new ApplyStages:
    def sync[A](stage: ApplyStage)(work: => A): A    = work
    def io[A](stage: ApplyStage)(work: IO[A]): IO[A] = work

/** How [[StateEngine.applyEventBatch]] turns its inputs into events.
  *
  * @param decode
  *   reads one input against the state the inputs ahead of it left, so a keystroke reaches whichever translator the
  *   focus they produced selects
  * @param isolate
  *   an event the caller must apply on its own; the batch stops before it and hands it back unapplied
  * @param slice
  *   how long the batch may keep applying inputs; it always applies at least one, then hands the rest back once this
  *   much time has passed, so the caller can publish what it has before carrying on
  * @param stages
  *   times the stages of applying, for the frame timings; times nothing unless given
  */
final case class EventBatchSteps[A](
    decode: (AppState, A) => Event,
    isolate: Event => Boolean,
    slice: FiniteDuration,
    stages: ApplyStages = ApplyStages.none
)

/** What one [[StateEngine.applyEventBatch]] call applied and the models either side of it. `remaining` is every input
  * it left unapplied: those after `isolated` when it stopped at an isolated event, otherwise those its time slice had
  * no room for.
  */
final case class EventBatch[A](
    applied: List[Event],
    before: Model,
    after: Model,
    isolated: Option[Event],
    remaining: List[A]
)

/** How a batch folds consecutive typed keys into one commit with the cursor centred once (#1985). `step` is the model a
  * key would commit before centring, or `None` for an event that must be applied on its own; `commit` centres and
  * commits a run from the model it started at, and hands back the commit's follow-up work (scheduling analysis and
  * saves, enqueueing LSP changes) for the batch to run. A run ends before any other event, so that event sees the
  * cursor centred, and after `maxKeys` keys. An undo snapshot a key records mid-run holds a viewport still waiting for
  * the caret; undo and redo place it when they restore it.
  */
final private[serenity] case class TypedRuns(
    step: (Event, Model, Long) => Option[Model],
    commit: (Model, Model, Model => Option[Model]) => IO[IO[Unit]],
    maxKeys: Int,
    // When each key is stamped as typed: what undo grouping and the typing quiet window read. A batch's own time slice
    // keeps the real clock.
    keyClock: IO[FiniteDuration] = IO.monotonic
)

private[serenity] object TypedRuns:

  /** Below `IncrementalWrap.MaxEditChars` (128 characters): centring a longer run would hand the wrap cache one edit
    * too large to re-wrap from the paragraph's previous rows, and it would wrap the paragraph cold.
    */
  val MaxKeys = 96

  val none: TypedRuns = TypedRuns((_, _, _) => None, (_, _, _) => IO.pure(IO.unit), 1)

object EventBatch:

  /** A run's keys, each with the time it was stepped at, so the run can be stepped again from another model. */
  final private case class TypedRun(start: Model, typed: Model, keys: Vector[(Event, Long)])

  /** Applies `inputs` as one batch. The follow-ups of a typed run are run as soon as anything after it in the batch is
    * applied, so that sees them done; those of the run that ends the batch are run after `published`, so what it
    * publishes is not kept waiting on work that draws nothing. Either way they run before the batch returns.
    */
  private[serenity] def applying[A](
    inputs: List[A],
    steps: EventBatchSteps[A],
    model: IO[Model],
    apply: Event => IO[Unit],
    typedRuns: TypedRuns = TypedRuns.none,
    published: EventBatch[A] => IO[Unit] = (_: EventBatch[A]) => IO.unit
  ): IO[EventBatch[A]] =
    def committed(run: Option[TypedRun]): IO[IO[Unit]] =
      run.fold(IO.pure(IO.unit))(pending =>
        steps.stages.io(ApplyStage.TypedCommit)(
          typedRuns.commit(
            pending.start,
            pending.typed,
            from =>
              pending.keys.foldLeft(Option(from))((model, key) => model.flatMap(typedRuns.step(key._1, _, key._2)))
          )
        )
      )
    def settle(run: Option[TypedRun]): IO[Unit] = committed(run).flatten
    def extended(run: Option[TypedRun], current: Model, typed: Model, key: (Event, Long)): TypedRun =
      run.fold(TypedRun(current, typed, Vector(key)))(pending =>
        pending.copy(typed = typed, keys = pending.keys :+ key)
      )
    def loop(
      remaining: List[A],
      applied: Vector[Event],
      run: Option[TypedRun],
      deadline: FiniteDuration
    ): IO[(Vector[Event], Option[Event], List[A], IO[Unit])] =
      remaining match
        case Nil => committed(run).map(followUps => (applied, None, Nil, followUps))
        case input :: rest =>
          IO.monotonic.product(typedRuns.keyClock).flatMap { (now, stamp) =>
            if applied.nonEmpty && now >= deadline then
              committed(run).map(followUps => (applied, None, remaining, followUps))
            else
              run.fold(model)(pending => IO.pure(pending.typed)).flatMap { current =>
                val event = steps.stages.sync(ApplyStage.Decode)(steps.decode(current.app, input))
                if steps.isolate(event) then committed(run).map(followUps => (applied, Some(event), rest, followUps))
                else
                  steps.stages.sync(ApplyStage.TypedStep)(typedRuns.step(event, current, stamp.toNanos)) match
                    case Some(typed) =>
                      val next = extended(run, current, typed, event -> stamp.toNanos)
                      if next.keys.size >= typedRuns.maxKeys then
                        settle(Some(next)) >> loop(rest, applied :+ event, None, deadline)
                      else loop(rest, applied :+ event, Some(next), deadline)
                    case None =>
                      settle(run) >> steps.stages.io(ApplyStage.Event)(apply(event)) >>
                        loop(rest, applied :+ event, None, deadline)
              }
          }
    for
      before                                    <- model
      start                                     <- IO.monotonic
      (applied, isolated, remaining, followUps) <- loop(inputs, Vector.empty, None, start + steps.slice)
      after                                     <- model
      batch = EventBatch(applied.toList, before, after, isolated, remaining)
      _ <- published(batch)
      _ <- followUps
    yield batch
