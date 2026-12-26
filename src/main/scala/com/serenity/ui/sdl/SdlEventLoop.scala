package com.serenity.ui.sdl

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import java.util.concurrent.{LinkedBlockingQueue, RejectedExecutionException}

import scala.annotation.tailrec
import scala.concurrent.ExecutionContext

import cats.effect.{IO, Resource}

/** The one thread that may call SDL and GL for a window. It waits inside SDL, so an event is seen as it arrives and an
  * idle window costs nothing; a task posted from another thread wakes that wait. Tasks run in the order they were
  * posted. Between runs of tasks it looks for events again, so neither holds the other up for longer than one of them
  * takes.
  *
  * Until it is given a [[SdlEventLoop.Source]] it waits for tasks alone, which is how SDL gets started on it.
  */
final private[sdl] class SdlEventLoop private (name: String) extends ExecutionContext:
  import SdlEventLoop.*

  private val tasks     = new LinkedBlockingQueue[Runnable]()
  private val source    = new AtomicReference[Option[Source]](None)
  private val wakeOwed  = new AtomicBoolean(false)
  private val ended     = new AtomicBoolean(false)
  private val arrived   = new AtomicReference(Batch.empty)
  private val asked     = new AtomicReference[Option[Batch => Unit]](None)
  private val sourceUse = new Object

  // Daemon so a window that was never released cannot keep the JVM alive.
  private val thread = new Thread(() => run(), name)
  thread.setDaemon(true)

  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  def execute(task: Runnable): Unit =
    // One lock with `end`, so a task is either run or refused, never left behind for a caller to wait on.
    sourceUse.synchronized {
      if ended.get then throw new RejectedExecutionException(s"the $name thread has ended")
      tasks.put(task)
    }
    if (Thread.currentThread ne thread) && wakeOwed.compareAndSet(false, true) then
      sourceUse.synchronized(source.get.foreach(_.wake()))

  def reportFailure(cause: Throwable): Unit = ExecutionContext.defaultReporter(cause)

  /** What the thread is doing now, read without waiting for it. */
  def describe: String =
    val at = thread.getStackTrace.headOption.fold("")(frame => s" at $frame")
    s"$name ${thread.getState}$at"

  /** Waits for `events` from here on. Only for a task on this thread. */
  def attach(events: Source): Unit = source.set(Some(events))

  /** Goes back to waiting for tasks alone; no wake reaches the source once this returns. Only for a task on this
    * thread.
    */
  def detach(): Unit = sourceUse.synchronized(source.set(None))

  /** The events since the last call, as soon as there are any. For one caller at a time. */
  def nextBatch: IO[Batch] =
    IO.async[Batch] { resume =>
      IO(execute { () =>
        asked.set(Some(batch => resume(Right(batch))))
        answer()
      }).as(Some(IO.unit))
    }

  private def end(): Unit = sourceUse.synchronized {
    ended.set(true)
    tasks.put(() => ())
  }

  @tailrec
  private def run(): Unit =
    source.get match
      case None         => runTask(tasks.take())
      case Some(events) =>
        // Before the queue is read: a task posted after that finds no wake owed, and wakes the wait below.
        wakeOwed.set(false)
        runTasks(tasks.size)
        if source.get.contains(events) then
          arrived.updateAndGet(_ ++ events.next(mayWait = tasks.isEmpty)): Unit
          answer()
    if !(ended.get && tasks.isEmpty) then run()

  @tailrec
  private def runTasks(count: Int): Unit =
    if count > 0 then
      Option(tasks.poll()).foreach(runTask)
      runTasks(count - 1)

  /** The thread has to survive a failed task: SDL's video calls belong to the one that initialised it. */
  private def runTask(task: Runnable): Unit =
    try task.run()
    catch case failure: Exception => reportFailure(failure)

  private def answer(): Unit =
    if arrived.get.events.nonEmpty then asked.getAndSet(None).foreach(_(arrived.getAndSet(Batch.empty)))

private[sdl] object SdlEventLoop:

  /** Events in the order they arrived, and the display scale read with them (0 when none of them changed it). */
  final case class Batch(events: List[SdlEvent.Stamped], scale: Double):

    def ++(later: Batch): Batch =
      if later.events.isEmpty then this
      else Batch(events ++ later.events, if later.scale > 0 then later.scale else scale)

  object Batch:
    val empty: Batch = Batch(Nil, 0.0)

  /** Where events come from. */
  trait Source:

    /** The events there are now, after waiting for one if there are none and it `mayWait`; empty when woken for a task.
      * Called on the loop's thread.
      */
    def next(mayWait: Boolean): Batch

    /** Ends a wait, or the next one if none is under way. Called on any thread. */
    def wake(): Unit

  /** Ending it runs the tasks already posted first. */
  def resource(name: String): Resource[IO, SdlEventLoop] =
    Resource.make(IO {
      val loop = new SdlEventLoop(name)
      loop.thread.start()
      loop
    })(loop => IO(loop.end()))
