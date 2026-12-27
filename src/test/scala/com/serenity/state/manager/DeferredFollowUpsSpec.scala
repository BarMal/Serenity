package com.serenity.state.manager

import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.{Event, ExtendSelectionRight, InsertChar, ResizeEvent}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.createBuffer
import com.serenity.state.models.AppState
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, SteppedClock, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import com.serenity.{TestTemp, setBufferForPane, setCursorPosition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** A commit's follow-up work (scheduling analysis, saves and the layout-ahead, enqueueing LSP changes) draws nothing,
  * so a batch publishes its damage before it runs the follow-ups of the typed run that ends it: the frame starts that
  * much sooner. The follow-ups still run inside the batch, on the committed state, in commit order, and before anything
  * after the run is applied.
  */
class DeferredFollowUpsSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]
  given IORuntime         = SteppedClock.runtime

  private enum Step:
    case FollowUp(state: AppState)
    case Published(after: AppState)

  /** An editor whose commits' follow-ups are recorded, through the layout-ahead every follow-up ends with. */
  private def editor(failing: Boolean = false): IO[(StateManager, ConcurrentLinkedQueue[Step])] =
    val steps = new ConcurrentLinkedQueue[Step]()
    val armed = new java.util.concurrent.atomic.AtomicBoolean(false)
    val recording: WrapAhead = state =>
      steps.add(Step.FollowUp(state))
      if armed.get then throw new IllegalStateException("follow-up failed")
    for
      stateManager <- acquire(
        StateManager(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("deferred-follow-ups")),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor,
          wrapAhead = _ => recording
        )
      )
      bufferId <- stateManager.createBuffer("first line\nsecond line\n", None)
      state    <- stateManager.getCurrentState
      paneId = state.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, bufferId)
      _ <- stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30)))
      _ <- stateManager.setCursorPosition(paneId, 0, 2)
      _ <- IO(steps.clear()) >> IO(armed.set(failing))
    yield (stateManager, steps)

  private val oneSlice: EventBatchSteps[Event] = EventBatchSteps((_, event) => event, _ => false, 1.hour)

  private def applied(
    stateManager: StateManager,
    steps: ConcurrentLinkedQueue[Step],
    events: List[Event]
  ): IO[EventBatch[Event]] =
    stateManager.applyEventBatch(events, oneSlice, batch => IO(steps.add(Step.Published(batch.after.app))).void)

  "A batch ending in a typed run" should "publish before it runs the run's follow-ups, on the committed state" in {
    val program = for
      (stateManager, steps) <- editor()
      batch                 <- applied(stateManager, steps, List(InsertChar('x'), InsertChar('y')))
    yield (steps.asScala.toList, batch.after.app)
    val (recorded, after) = program.unsafeRunSync()
    recorded match
      case List(Step.Published(published), Step.FollowUp(followed)) =>
        (published eq after, followed eq after) shouldBe ((true, true))
      case other => fail(s"recorded $other")
  }

  it should "run a typed run's follow-ups before an event after it in the same batch is applied" in {
    val program = for
      (stateManager, steps) <- editor()
      _                     <- applied(stateManager, steps, List(InsertChar('x'), ExtendSelectionRight))
    yield steps.asScala.toList
    program.unsafeRunSync().map(_.ordinal) shouldBe List(0, 0, 1)
  }

  it should "have run every follow-up before the next batch is applied" in {
    val program = for
      (stateManager, steps) <- editor()
      _                     <- applied(stateManager, steps, List(InsertChar('x')))
      _                     <- applied(stateManager, steps, List(InsertChar('y')))
    yield steps.asScala.toList
    program.unsafeRunSync().map(_.ordinal) shouldBe List(1, 0, 1, 0)
  }

  "A failing follow-up" should "fail the batch after its state is committed, as it did inline" in {
    val program = for
      (stateManager, steps) <- editor(failing = true)
      outcome               <- applied(stateManager, steps, List(InsertChar('x'))).attempt
      state                 <- stateManager.getCurrentState
    yield (
      outcome.left.toOption.map(_.getMessage),
      state.persisted.buffers.values.exists(_.document.content.toString.startsWith("fixrst"))
    )
    program.unsafeRunSync() shouldBe ((Some("follow-up failed"), true))
  }

  "A typed key dispatched on its own" should "run its follow-ups as it commits" in {
    val program = for
      (stateManager, steps) <- editor()
      _                     <- stateManager.applyEvent(InsertChar('x'))
      state                 <- stateManager.getCurrentState
    yield (steps.asScala.toList, state)
    val (recorded, state) = program.unsafeRunSync()
    recorded match
      case List(Step.FollowUp(followed)) => (followed eq state) shouldBe true
      case other                         => fail(s"recorded $other")
  }
