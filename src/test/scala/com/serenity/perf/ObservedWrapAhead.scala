package com.serenity.perf

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.state.manager.{QuietTimer, ScrollCountExecutor, WrapAhead}
import com.serenity.state.models.AppState
import com.serenity.ui.layout.WrappedLineCache

/** The editor's own wrap-ahead, on its own timer and threads, that can be waited for. */
final private[perf] class ObservedWrapAhead(
    timer: QuietTimer = QuietTimer.shared,
    executor: Executor = ScrollCountExecutor.shared,
    wrap: (AppState, WrappedLineCache) => Unit = WrapAhead.prepare
):
  private val committed = new AtomicReference[Option[AppState]](None)
  private val wrapped   = new AtomicReference[List[AppState]](Nil)

  def into(wrapCache: WrappedLineCache): WrapAhead =
    val ahead = WrapAhead.prefetching(
      state =>
        wrap(state, wrapCache)
        wrapped.updateAndGet(state :: _): Unit
      ,
      timer,
      executor
    )
    state =>
      committed.set(Some(state))
      ahead.after(state)

  def latestIsWrapped: Boolean = committed.get.exists(latest => wrapped.get.exists(_ eq latest))

  def awaitLatest: IO[Unit] =
    IO(latestIsWrapped)
      .flatMap(done => IO.unlessA(done)(IO.sleep(1.milli) >> awaitLatest))
      .timeoutTo(10.seconds, IO.raiseError(new IllegalStateException("the next page was never wrapped ahead")))
