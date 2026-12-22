package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.PageDown
import com.serenity.state.manager.{StateManager, WrapAhead}
import com.serenity.state.models.{AppState, BufferId}
import com.serenity.ui.layout.WrappedLineCache

/** The first PageDown of a session (#2489): every call pages a session nobody has paged yet, once its quiet period has
  * passed and the next page is wrapped ahead, as in an editor left open for a moment. `page_down_up` cannot see this
  * cost, as its pages are all wrapped by its own warm-up.
  */
private[perf] object FirstPageDownBenchmarks:

  private val CaretLine  = 100
  private val Warmups    = 5
  private val Iterations = 12

  def benchmarks(using IORuntime): List[BenchmarkRunner.Benchmark] =
    List(
      BenchmarkRunner.Benchmark.fresh("laptop.input.state_manager.first_page_down_cold", Warmups, Iterations)(
        wrappedAheadSession()
      )(
        verify = session =>
          val before = session.caretLine
          val wraps  = session.wrapsDuring(session.pageDown())
          val after  = session.caretLine
          assert(after.zip(before).exists(_ > _), s"the first PageDown did not move the caret: $before -> $after")
          assert(wraps == 0L, s"the first PageDown wrapped $wraps lines that should have been wrapped ahead of it")
        ,
        run = _.pageDown()
      )
    )

  final class Session(stateManager: StateManager, bufferId: BufferId)(using IORuntime):

    def pageDown(): Unit = stateManager.applyEvent(PageDown).unsafeRunSync()

    def caretLine: Option[Int] =
      stateManager.getCurrentState
        .unsafeRunSync()
        .persisted
        .buffers
        .get(bufferId)
        .flatMap(_.editing.cursorPositions.headOption)
        .map(_.line)

    def wrapsDuring(work: => Unit): Long =
      val before = wraps
      work
      wraps - before

    private def wraps: Long =
      stateManager.renderCaches.wrappedLines match
        case counted: WrappedLineCache.Bounded => counted.wrapStats.coldWraps + counted.wrapStats.incrementalWraps
        case other                             => sys.error(s"${other.getClass.getName} does not count its wraps")

  def sessionWith(wrapAhead: WrappedLineCache => WrapAhead)(using IORuntime): Session =
    val (stateManager, bufferId) = LaptopFrameBenchmarks.proseStateManager(
      cursorLine = CaretLine,
      wrapAhead = wrapAhead
    )
    Session(stateManager, bufferId)

  private def wrappedAheadSession()(using IORuntime): Session =
    val ahead   = ObservedWrapAhead()
    val session = sessionWith(ahead.into)
    ahead.awaitLatest.unsafeRunSync()
    session

  /** The editor's own wrap-ahead, on its own timer and threads, that can be waited for. */
  final private class ObservedWrapAhead:
    private val committed = new AtomicReference[Option[AppState]](None)
    private val prepared  = new AtomicReference[Option[AppState]](None)

    def into(wrapCache: WrappedLineCache): WrapAhead =
      val ahead = WrapAhead.prefetching { state =>
        WrapAhead.prepare(state, wrapCache)
        prepared.set(Some(state))
      }
      state =>
        committed.set(Some(state))
        ahead.after(state)

    def awaitLatest: IO[Unit] =
      IO(committed.get.zip(prepared.get).exists(_ eq _))
        .flatMap(done => IO.unlessA(done)(IO.sleep(1.milli) >> awaitLatest))
        .timeoutTo(10.seconds, IO.raiseError(new IllegalStateException("the next page was never wrapped ahead")))
