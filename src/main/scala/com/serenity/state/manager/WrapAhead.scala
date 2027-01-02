package com.serenity.state.manager

import java.util.concurrent.atomic.{AtomicLong, AtomicReference}
import java.util.concurrent.{ConcurrentHashMap, Executor}

import scala.concurrent.duration.*
import scala.util.Try

import com.serenity.state.models.{AppState, Focus}
import com.serenity.ui.layout.WrappedLineCache

/** Lays out, off the input path, the rows the focused pane's next page move will ask for. A page move wraps a few
  * screens around the caret before it moves it, and wrapping text for the first time there was the slowest work of a
  * PageDown into unseen text (#2489); laid out ahead into the wrap cache the move reads, the move finds it all wrapped.
  * Nothing is shown from it: the geometry is dropped and only the cache keeps what it wrapped.
  *
  * It runs on [[LayoutAheadExecutor]]'s threads, and like the counting threads takes the wrap cache's and row index's
  * monitors only to read and store an entry, never while it wraps. A newer commit (an edit, a resize, a font change)
  * replaces a pending run; one already running finishes for its own state, under its own keys.
  */
trait WrapAhead:
  /** `state` was just committed. */
  def after(state: AppState): Unit

  /** Work to start once a frame showing `state`, just handed to [[after]], is on screen: it would take cores from that
    * frame if it started sooner. It runs on the thread that reports the frame, so it only hands off.
    */
  def onceShown(state: AppState): Option[() => Unit] = None

  /** Lays out the view of `target`, which its caller commits once this returns, on the caller's thread. A view that
    * cannot be laid out is left to its own frame.
    */
  def layOut(target: AppState): Unit = ()

object WrapAhead:

  val none: WrapAhead = _ => ()

  /** Both `first` and `second`, in that order, for every commit. */
  def both(first: WrapAhead, second: WrapAhead): WrapAhead =
    new WrapAhead:
      def after(state: AppState): Unit =
        first.after(state)
        second.after(state)

      override def layOut(target: AppState): Unit =
        first.layOut(target)
        second.layOut(target)

      override def onceShown(state: AppState): Option[() => Unit] =
        List(first, second)
          .flatMap(_.onceShown(state))
          .reduceOption((one, other) =>
            () =>
              one()
              other()
          )

  /** How long the input stays quiet before the window is laid out: a burst of typing gives it no gap, typing at a
    * steady pace or paging does.
    */
  val QuietPeriod: FiniteDuration = 50.millis

  /** Lays out ahead with `prepare` once commits have been quiet for `quiet`, for the latest state only. */
  def prefetching(
    prepare: AppState => Unit,
    timer: QuietTimer = QuietTimer.shared,
    executor: Executor = LayoutAheadExecutor.shared,
    quiet: FiniteDuration = QuietPeriod,
    failures: PrepareFailures = PrepareFailures.logging()
  ): WrapAhead =
    val pending = new AtomicReference[() => Unit](() => ())
    state =>
      val cancel = timer.after(quiet)(() => executor.execute(() => reporting(prepare, state, failures)))
      pending.getAndSet(cancel)()

  /** Runs `prepare` off the input path, where a failure has no caller to reach, so it goes to `failures`. */
  private[manager] def reporting(prepare: AppState => Unit, state: AppState, failures: PrepareFailures): Unit =
    Try(prepare(state)).failed.foreach(failures.report)

  /** Failed runs of laying out ahead: every one counted, and the first of each kind of exception logged, so a fault
    * that recurs at every quiet gap shows once instead of flooding the log.
    */
  final class PrepareFailures(log: Throwable => Unit):
    private val failed = new AtomicLong(0L)
    private val kinds  = ConcurrentHashMap.newKeySet[Class[?]]()

    def count: Long = failed.get

    def report(failure: Throwable): Unit =
      val _ = failed.incrementAndGet()
      if kinds.add(failure.getClass) then log(failure)

  object PrepareFailures:
    def apply(log: Throwable => Unit): PrepareFailures = new PrepareFailures(log)

    private val logger = System.getLogger("com.serenity.state.manager.WrapAhead")

    /** A new count for each wrap-ahead, so it lives as long as the runtime that owns that wrap-ahead. */
    def logging(): PrepareFailures =
      PrepareFailures(failure =>
        logger.log(
          System.Logger.Level.WARNING,
          "Laying out ahead failed; later failures of the same kind are counted, not logged",
          failure
        )
      )

  /** Lays out ahead into `wrapCache`. */
  def into(wrapCache: WrappedLineCache): WrapAhead = prefetching(prepare(_, wrapCache))

  /** The window the focused editor pane's next page move asks for, wrapped into `wrapCache`. */
  def prepare(state: AppState, wrapCache: WrappedLineCache): Unit =
    state.persisted.focus match
      case Focus.EditorPane(paneId) => EditorGeometryProducer.pageSized(state, paneId, wrapCache): Unit
      case _                        => ()
