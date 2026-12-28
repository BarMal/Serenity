package com.serenity.perf

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.FiniteDuration

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.{InsertChar, PageDown, PageUp}
import com.serenity.state.manager.{EditorGeometryProducer, QuietTimer, StateManager, WrapAhead}
import com.serenity.state.models.{AppState, PaneId}
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import com.serenity.ui.layout.WrappedLineCache
import com.serenity.{TestTemp, rope}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** A page move lays out a few screens around the caret before it moves it; wrapping that text for the first time is
  * what made the first PageDown into unseen text the slowest key (#2489). Once input goes quiet, the window the next
  * page move asks for is laid out ahead, off the input path, into the wrap cache the move reads.
  */
class WrapAheadSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private val pane = PaneId(0)

  private def prose: AppState =
    val state = LaptopFrameBenchmarks.proseStateOf(BenchmarkFixtures.loremIpsumProse(300))
    state.copy(persisted = state.persisted.copy(config = state.persisted.config.withWordWrap(true)))

  private def wraps(cache: WrappedLineCache.Bounded): Long =
    cache.wrapStats.coldWraps + cache.wrapStats.incrementalWraps

  /** Runs what the timer is handed only when the test says the input has gone quiet. */
  final private class HeldTimer extends QuietTimer:
    val held = new AtomicReference[Option[Runnable]](None)

    def after(delay: FiniteDuration)(task: Runnable): () => Unit =
      held.set(Some(task))
      () => held.updateAndGet(current => current.filterNot(_ eq task)): Unit

    def fire(): Unit = held.getAndSet(None).foreach(_.run())

  private val direct: Executor = _.run()

  "A page move after its window was laid out ahead" should "wrap nothing on the input path" in {
    val cache = TestMeasure.wrapCache()
    WrapAhead.prepare(prose, cache)
    val before = wraps(cache)

    EditorGeometryProducer.forEvent(PageDown, prose, pane, cache) should not be empty
    EditorGeometryProducer.forEvent(PageUp, prose, pane, cache) should not be empty

    wraps(cache) shouldBe before
  }

  "A page move with nothing laid out ahead" should "wrap its window as it moves" in {
    val cache  = TestMeasure.wrapCache()
    val before = wraps(cache)

    EditorGeometryProducer.forEvent(PageDown, prose, pane, cache) should not be empty

    wraps(cache) should be > before
  }

  "Laying out ahead" should "wait for the input to go quiet" in {
    val timer    = new HeldTimer
    val prepared = new AtomicReference[List[AppState]](Nil)
    val ahead    = WrapAhead.prefetching(state => prepared.updateAndGet(state :: _): Unit, timer, direct)

    ahead.after(prose)

    prepared.get shouldBe Nil
    timer.fire()
    prepared.get should have size 1
  }

  it should "lay out only for the latest state once a burst of commits goes quiet" in {
    val timer    = new HeldTimer
    val prepared = new AtomicReference[List[AppState]](Nil)
    val ahead    = WrapAhead.prefetching(state => prepared.updateAndGet(state :: _): Unit, timer, direct)
    val first    = prose
    val latest   = first.copy(persisted = first.persisted.copy(focus = first.persisted.focus))

    ahead.after(first)
    ahead.after(latest)
    timer.fire()

    prepared.get.map(_ eq latest) shouldBe List(true)
  }

  it should "drop a pending run for the old width when the pane is resized" in {
    val timer    = new HeldTimer
    val prepared = new AtomicReference[List[AppState]](Nil)
    val ahead    = WrapAhead.prefetching(state => prepared.updateAndGet(state :: _): Unit, timer, direct)
    val narrow   = prose
    val wide = narrow.copy(runtime =
      narrow.runtime.copy(viewportSize = narrow.runtime.viewportSize.map(size => size.copy(width = size.width + 40)))
    )

    ahead.after(narrow)
    ahead.after(wide)
    timer.fire()

    prepared.get.map(_.runtime.viewportSize) shouldBe List(wide.runtime.viewportSize)
  }

  it should "lay out nothing when no editor pane has the focus" in {
    val cache = TestMeasure.wrapCache()
    val unfocused =
      prose.copy(persisted = prose.persisted.copy(focus = com.serenity.state.models.Focus.Modal))
    val before = wraps(cache)

    WrapAhead.prepare(unfocused, cache)

    wraps(cache) shouldBe before
  }

  "A state manager made to lay out ahead" should "hand every commit to it" in {
    given IORuntime          = IORuntime.global
    given LoggerFactory[IO]  = NoOpFactory[IO]
    given rope.Balance       = rope.Balance.default
    val committed            = new AtomicReference[List[AppState]](Nil)
    val recording: WrapAhead = state => committed.updateAndGet(state :: _): Unit
    val stateManager = acquire(
      StateManager
        .apply(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("serenity-wrap-ahead")),
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor,
          wrapAhead = _ => recording
        )
    )
      .unsafeRunSync()

    stateManager.applyEvent(InsertChar('x')).unsafeRunSync()

    committed.get should not be empty
    committed.get.headOption.map(_.persisted.buffers.values.exists(_.document.content.toString.contains("x"))) shouldBe
      Some(true)
  }
