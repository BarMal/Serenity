package com.serenity.state.manager

import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Random

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.{Event, InsertChar, Redo, ResizeEvent, Undo}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.models.*
import com.serenity.state.undo.HistoryEntry
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import com.serenity.{TestTemp, setBufferForPane, setCursorPosition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** A typed key that records an undo step still joins the run under way (#1985): the snapshot it records holds a
  * viewport waiting for the caret rather than the run's uncentred one, and undo or redo places it again on restore.
  */
class TypedRunsJoinSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]

  private val words =
    "lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor incididunt ut labore".split(" ")

  private def proseDocument: String =
    val random = new Random(1985)
    Vector
      .fill(120)(Vector.fill(40 + random.nextInt(80))(words(random.nextInt(words.length))).mkString(" ") + ".")
      .mkString("\n\n")

  private val smartPunctuation = AppConfig.default.withWordWrap(true).withSmartPunctuation(true)

  /** What keys are stamped with: a millisecond per key, so a stalled runner never reads as a pause that ends an undo
    * step (`EditClock.Pause`) in one editor and not another (#3474); a test that wants one says so with `pause`.
    */
  final private class KeyClock:
    private val time                = Ref.unsafe[IO, FiniteDuration](0.nanos)
    val read: IO[FiniteDuration]    = time.updateAndGet(_ + 1.millis)
    def pause(over: FiniteDuration) = time.update(_ + over)

  private def editor: IO[(StateManager, BufferId)] = editor(smartPunctuation, KeyClock())

  private def editor(config: AppConfig, clock: KeyClock): IO[(StateManager, BufferId)] =
    for
      stateManager <- acquire(
        StateManager(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("typed-run-join")),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor,
          keyClock = clock.read
        )
      )
      _        <- stateManager.updateState(state => state.copy(persisted = state.persisted.copy(config = config)))
      bufferId <- stateManager.createBuffer(proseDocument, None)
      state    <- stateManager.getCurrentState
      paneId = state.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, bufferId)
      _ <- stateManager.applyEvent(ResizeEvent(ViewportSize(110, 36)))
      _ <- stateManager.setCursorPosition(paneId, 60, 30)
      _ <- stateManager.applyEvent(InsertChar('w'))
    yield (stateManager, bufferId)

  /** Each quote is substituted for a curly one, a step undo records on its own, in the middle of the run. */
  private val keys: List[Event] = "he said \"so long\" and 'left' at once".toList.map(InsertChar(_))

  private val oneSlice: EventBatchSteps[Event] = EventBatchSteps((_, event) => event, _ => false, 1.hour)

  final private case class Run(commits: Int, models: Vector[Model])

  private def typedAsOneBatch(stateManager: StateManager): IO[Run] = typedAsOneBatch(stateManager, keys)

  private def typedAsOneBatch(stateManager: StateManager, keys: List[Event]): IO[Run] =
    val accepted = new ConcurrentLinkedQueue[Model]()
    val commits  = new ConcurrentLinkedQueue[Unit]()
    val events   = stateManager.composition.events
    val recording = TypedRuns(
      (event, model, nowNanos) =>
        events.typedRunStep(event, model, nowNanos).map { typed =>
          accepted.add(typed); typed
        },
      (start, typed, restep) => IO(commits.add(())) >> events.commitTypedRun(start, typed, restep),
      TypedRuns.MaxKeys,
      events.keyClock
    )
    events
      .dispatch(
        EventBatch.applying(keys, oneSlice, stateManager.getModel, events.applyEventOnDispatcher, recording).void
      )
      .map(_ => Run(commits.size, accepted.asScala.toVector))

  private def centred(state: AppState, bufferId: BufferId): Option[Boolean] =
    state.persisted.buffers.get(bufferId).flatMap { buffer =>
      buffer.editing.cursorPositions.headOption.map(cursor =>
        CursorViewport
          .adjustForCursor(buffer, state, cursor, TestMeasure.wrapCache())
          .copy(placement = ViewportPlacement.Placed) ==
          buffer.viewport
      )
    }

  "A typed run" should "take a key that records an undo step rather than settle before it" in {
    val run = (for
      (stateManager, _) <- editor
      run               <- typedAsOneBatch(stateManager)
    yield run).unsafeRunSync()

    run.models.size shouldBe keys.size
    run.commits shouldBe 1
  }

  it should "leave the snapshot such a key records holding a viewport that waits for the caret" in {
    val program = for
      (stateManager, bufferId) <- editor
      before                   <- stateManager.getModel
      run                      <- typedAsOneBatch(stateManager)
      model                    <- stateManager.getModel
    yield (before, run, model, bufferId)
    val (before, run, model, bufferId) = program.unsafeRunSync()

    val alreadyRecorded = before.undo.undoStack
    val recordedMidRun = run.models.lastOption.toVector
      .flatMap(_.undo.undoStack)
      .filterNot(alreadyRecorded.contains)
      .collect { case edit: HistoryEntry.BufferEdit => edit }
    recordedMidRun should not be empty
    recordedMidRun.map(_.snapshot.viewport.placement).distinct shouldBe Vector(ViewportPlacement.FollowCaret)
    model.app.persisted.buffers.get(bufferId).map(_.viewport.placement) shouldBe Some(ViewportPlacement.Placed)
  }

  it should "commit a centred, placed viewport once it settles" in {
    val program = for
      (stateManager, bufferId) <- editor
      _                        <- typedAsOneBatch(stateManager)
      state                    <- stateManager.getCurrentState
    yield centred(state, bufferId)

    program.unsafeRunSync() shouldBe Some(true)
  }

  "Undo and redo" should "commit a placed viewport centred on the restored cursor, whichever step was restored" in {
    val program = for
      (stateManager, bufferId) <- editor
      _                        <- typedAsOneBatch(stateManager)
      undone <- List.fill(8)(Undo).traverse { undo =>
        stateManager.applyEvent(undo) >> stateManager.getCurrentState.map(centred(_, bufferId))
      }
      redone <- List.fill(8)(Redo).traverse { redo =>
        stateManager.applyEvent(redo) >> stateManager.getCurrentState.map(centred(_, bufferId))
      }
      state <- stateManager.getCurrentState
    yield (undone ++ redone, state.persisted.buffers.values.map(_.viewport.placement).toSet)

    val (centredAfterEach, placements) = program.unsafeRunSync()
    centredAfterEach.distinct shouldBe List(Some(true))
    placements shouldBe Set(ViewportPlacement.Placed)
  }

  private def shown(stateManager: StateManager, bufferId: BufferId) =
    stateManager.getCurrentState.map(
      _.persisted.buffers
        .get(bufferId)
        .map(buffer => (buffer.document.content.toString, buffer.editing, buffer.viewport))
    )

  /** Types the keys into one editor as batches and into another one at a time, pausing both before key `pauseAt` if
    * given, then undoes and redoes in both; gives how many undo steps each recorded and the steps where they differ.
    */
  private def batchedAgainstPerKey(pauseAt: Option[Int]): IO[(Int, Int, List[String])] =
    val config = smartPunctuation.withColumnMode(true)
    // A clock each: on one shared clock the batched editor's pause would be a gap the other sees before it types at all.
    val (batchedClock, perKeyClock)       = (KeyClock(), KeyClock())
    val (before, after)                   = keys.splitAt(pauseAt.getOrElse(keys.size))
    def pause(clock: KeyClock)            = IO.whenA(pauseAt.isDefined)(clock.pause(2.seconds))
    def steps(stateManager: StateManager) = stateManager.getModel.map(_.undo.undoStack.size)
    for
      (batched, bufferId) <- editor(config, batchedClock)
      (perKey, _)         <- editor(config, perKeyClock)
      _ <- typedAsOneBatch(batched, before) >> pause(batchedClock) >> IO.whenA(after.nonEmpty)(
        typedAsOneBatch(batched, after).void
      )
      _            <- before.traverse_(perKey.applyEvent) >> pause(perKeyClock) >> after.traverse_(perKey.applyEvent)
      batchedSteps <- steps(batched)
      perKeySteps  <- steps(perKey)
      differ <- (List.fill(8)(Undo) ++ List.fill(8)(Redo)).zipWithIndex.traverse { (event, index) =>
        for
          _        <- batched.applyEvent(event)
          _        <- perKey.applyEvent(event)
          expected <- shown(perKey, bufferId)
          actual   <- shown(batched, bufferId)
        yield Option.when(actual != expected)(s"$event #$index")
      }
    yield (batchedSteps, perKeySteps, differ.flatten)

  "Undo and redo in column mode" should "reach the viewports that dispatching the keys one by one does" in {
    val (_, _, differ) = batchedAgainstPerKey(None).unsafeRunSync()
    differ shouldBe empty
  }

  it should "end a step at a pause in both editors alike" in {
    // Mid-word in 'left', where nothing else ends a step: a pause over `EditClock.Pause` there ending one in only one
    // of the editors is what #3474's failure was.
    val pauseAt                             = keys.indexOf(InsertChar('f'))
    val (unpausedSteps, _, _)               = batchedAgainstPerKey(None).unsafeRunSync()
    val (batchedSteps, perKeySteps, differ) = batchedAgainstPerKey(Some(pauseAt)).unsafeRunSync()
    (batchedSteps, perKeySteps) shouldBe (unpausedSteps + 1, unpausedSteps + 1)
    differ shouldBe empty
  }
