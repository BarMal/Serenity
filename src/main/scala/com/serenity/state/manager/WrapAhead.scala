package com.serenity.state.manager

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.util.Try

import com.serenity.state.models.{AppState, Focus}
import com.serenity.ui.layout.WrappedLineCache

/** Lays out, off the input path, the rows the focused pane's next page move will ask for. A page move wraps a few
  * screens around the caret before it moves it, and wrapping text for the first time there was the slowest work of a
  * PageDown into unseen text (#2489); laid out ahead into the wrap cache the move reads, the move finds it all wrapped.
  * Nothing is shown from it: the geometry is dropped and only the cache keeps what it wrapped.
  *
  * It runs on [[ScrollCountExecutor]]'s threads, which already measure rows off the input path, and like them takes the
  * wrap cache's and row index's monitors only to read and store an entry, never while it wraps. A newer commit (an
  * edit, a resize, a font change) replaces a pending run; one already running finishes for its own state, under its own
  * keys.
  */
trait WrapAhead:
  /** `state` was just committed. */
  def after(state: AppState): Unit

object WrapAhead:

  val none: WrapAhead = _ => ()

  /** Both `first` and `second`, in that order, for every commit. */
  def both(first: WrapAhead, second: WrapAhead): WrapAhead =
    state =>
      first.after(state)
      second.after(state)

  /** How long the input stays quiet before the window is laid out: a burst of typing gives it no gap, typing at a
    * steady pace or paging does.
    */
  val QuietPeriod: FiniteDuration = 50.millis

  /** Lays out ahead with `prepare` once commits have been quiet for `quiet`, for the latest state only. */
  def prefetching(
    prepare: AppState => Unit,
    timer: QuietTimer = QuietTimer.shared,
    executor: Executor = ScrollCountExecutor.shared,
    quiet: FiniteDuration = QuietPeriod
  ): WrapAhead =
    val pending = new AtomicReference[() => Unit](() => ())
    state =>
      val cancel = timer.after(quiet)(() => executor.execute(() => Try(prepare(state)): Unit))
      pending.getAndSet(cancel)()

  /** Lays out ahead into `wrapCache`. */
  def into(wrapCache: WrappedLineCache): WrapAhead = prefetching(prepare(_, wrapCache))

  /** The window the focused editor pane's next page move asks for, wrapped into `wrapCache`. */
  def prepare(state: AppState, wrapCache: WrappedLineCache): Unit =
    state.persisted.focus match
      case Focus.EditorPane(paneId) => EditorGeometryProducer.pageSized(state, paneId, wrapCache): Unit
      case _                        => ()
