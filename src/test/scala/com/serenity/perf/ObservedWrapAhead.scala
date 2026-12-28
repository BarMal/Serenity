package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.{Executor, Executors, ThreadFactory, TimeUnit}

import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.state.manager.{QuietTimer, WrapAhead}
import com.serenity.state.models.AppState
import com.serenity.ui.layout.WrappedLineCache

/** The editor's own wrap-ahead, on a timer and threads of its own, that can be waited for. The app's shared ones serve
  * every suite in the test JVM, which kept a run queued past the wait (#2559).
  */
final private[perf] class ObservedWrapAhead(
    timer: QuietTimer = ObservedWrapAhead.timer,
    executor: Executor = ObservedWrapAhead.executor,
    wrap: (AppState, WrappedLineCache) => Unit = WrapAhead.prepare
):
  private val committed = new AtomicReference[Option[AppState]](None)
  private val wrapped   = new AtomicReference[List[AppState]](Nil)
  private val failed    = new AtomicReference[Option[Throwable]](None)
  private val failures  = WrapAhead.PrepareFailures(failure => failed.compareAndSet(None, Some(failure)): Unit)

  def into(wrapCache: WrappedLineCache): WrapAhead =
    val ahead = WrapAhead.prefetching(
      state =>
        wrap(state, wrapCache)
        wrapped.updateAndGet(state :: _): Unit
      ,
      timer,
      executor,
      failures = failures
    )
    state =>
      committed.set(Some(state))
      ahead.after(state)

  def latestIsWrapped: Boolean = committed.get.exists(latest => wrapped.get.exists(_ eq latest))

  def awaitLatest: IO[Unit] =
    IO(failed.get)
      .flatMap {
        case Some(failure) => IO.raiseError(failure)
        case None          => IO(latestIsWrapped).flatMap(done => IO.unlessA(done)(IO.sleep(1.milli) >> awaitLatest))
      }
      .timeoutTo(10.seconds, IO.raiseError(new IllegalStateException("the next page was never wrapped ahead")))

private[perf] object ObservedWrapAhead:

  private def daemon(name: String): ThreadFactory = runnable =>
    val thread = new Thread(runnable, name)
    thread.setDaemon(true)
    thread

  private lazy val scheduler = Executors.newSingleThreadScheduledExecutor(daemon("observed-wrap-ahead-quiet"))

  lazy val timer: QuietTimer = new QuietTimer:
    def after(delay: FiniteDuration)(task: Runnable): () => Unit =
      val scheduled = scheduler.schedule(task, delay.toNanos, TimeUnit.NANOSECONDS)
      () => scheduled.cancel(false): Unit

  lazy val executor: Executor = Executors.newFixedThreadPool(2, daemon("observed-wrap-ahead"))
