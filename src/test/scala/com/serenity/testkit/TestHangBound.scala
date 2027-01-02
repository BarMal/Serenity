package com.serenity.testkit

import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.{Executors, ScheduledExecutorService, TimeUnit}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

import org.scalatest.ResourcefulReporter
import org.scalatest.events.{
  Event,
  SuiteAborted,
  SuiteCompleted,
  TestCanceled,
  TestFailed,
  TestPending,
  TestStarting,
  TestSucceeded
}

/** How long any single test may run before the suite run gives up on it.
  *
  * Applied to every suite by [[TestHangBoundReporter]], which `build.sbt` registers with ScalaTest's `-C`: no suite
  * extends or mixes in anything. A test that outlives its bound has its thread interrupted, which fails it, under its
  * own name, with a thread dump in the log; the run goes on with the next test. A test that runs on through the
  * interrupt and ends without failing is not a pass: the run goes on, and fails at its end naming the test.
  */
object TestHangBound:

  /** Above the slowest single test measured on any runner. The audit of #2557 found the slowest, bar one since split
    * up, at 53.3 s on Linux; macOS runs about 3.4 times slower, so near 180 s. Under the job guards (40 and 52 minutes)
    * it turns a hang from losing the whole job, with no test name, into one failed test.
    */
  val Default: FiniteDuration = 5.minutes

  /** Suites with a test the default would fail on a slow runner; none has one now. A suite is named by its class so
    * that this stays a table, not a trait every such suite must remember to mix in; [[TestHangBoundSpec]] checks each
    * name resolves.
    */
  val SuiteBounds: Map[String, FiniteDuration] = Map.empty

  def boundFor(suiteClassName: Option[String]): FiniteDuration =
    suiteClassName.flatMap(SuiteBounds.get).getOrElse(Default)

  /** The thread ScalaTest named in the test's start event; a test that has already finished and a thread already gone
    * are both nothing to interrupt.
    */
  def interruptThread(name: String): Unit =
    liveThread(name).foreach(_.interrupt())

  /** ScalaTest gives a thread the suite's name only while the suite runs on it, so a name no live thread has is a suite
    * that has returned.
    */
  def isLiveThread(name: String): Boolean = liveThread(name).isDefined

  private def liveThread(name: String): Option[Thread] =
    Thread.getAllStackTraces.keySet.asScala.find(_.getName == name)

  /** The tests interrupted at their bound and not seen to fail since. Whatever is left when the run ends ran past its
    * bound without failing, and the run fails for it.
    */
  trait Overdue:
    def interrupted(test: String): Unit
    def failed(test: String): Unit

  object Overdue:

    /** Kept one test to a line in a system property, for the `Tests.Cleanup` in `build.sbt` to read: sbt runs the
      * suites in its own JVM, but loads them through another class loader than the build's.
      */
    def inProperty(property: String): Overdue = new Overdue:
      def interrupted(test: String): Unit = update(_ :+ test)

      def failed(test: String): Unit = update(_.filterNot(_ == test))

      // Every reporter of the run writes the one property, so they take turns on the one lock.
      private def update(change: List[String] => List[String]): Unit = Overdue.synchronized {
        val tests = change(Option(System.getProperty(property)).toList.flatMap(_.linesIterator))
        if tests.isEmpty then System.clearProperty(property)
        else System.setProperty(property, tests.mkString(System.lineSeparator))
        ()
      }

  /** A reporter cannot fail a test itself: ScalaTest has told sbt the result before any reporter hears of it. */
  val OverdueProperty = "serenity.test.overdueAtHangBound"

end TestHangBound

/** Interrupts any test that runs past its [[TestHangBound]], and aborts the run, naming the test, if it ignores the
  * interrupt and does not return.
  *
  * A test interrupted here stays in `overdue` unless it then fails, so one that ends any other way is never left as a
  * pass. Its end is not always reported: ScalaTest passes each event to its reporters through a queue whose `put`
  * throws on a thread whose interrupt flag is set, and drops the event (#2854). So a test whose thread was running its
  * suite at the interrupt is also taken to have ended once that thread starts another test or leaves the suite, and the
  * run is not aborted for it.
  *
  * Time is counted as [[HangBound]] counts it: wall time less the time the collectors had the JVM stopped, so a long
  * pause on a loaded runner cannot fail a test that was about to finish. A test under `TestControl` runs in real time
  * on its own thread and is bound like any other; the mocked clock is not read.
  *
  * Caution, here be imagine dragons: that an interrupt unblocks a test depends on the test blocking in something
  * interruptible. `unsafeRunSync` on a Cats Effect `IO` is (the bound's own spec runs an `IO.never` to check); a busy
  * loop or an uninterruptible region is not, and the abort after `grace` is for those.
  *
  * @param alive
  *   whether a live thread has the name ScalaTest gave in a test's start event
  * @param report
  *   renders the log entry for an overdue test, given the line that names it
  * @param period
  *   how often to check, or `None` to leave [[check]] to the caller
  */
final class TestHangBoundReporter(
    boundFor: Option[String] => FiniteDuration,
    nanoTime: () => Long,
    paused: HangBound.PausedTime,
    interrupt: String => Unit,
    alive: String => Boolean,
    report: String => String,
    emit: String => Unit,
    abort: String => Unit,
    overdue: TestHangBound.Overdue,
    grace: FiniteDuration,
    period: Option[FiniteDuration]
) extends ResourcefulReporter:

  def this() = this(
    TestHangBound.boundFor,
    () => System.nanoTime,
    HangBound.PausedTime.jvm,
    TestHangBound.interruptThread,
    TestHangBound.isLiveThread,
    alert => HangReport.render(alert, HangReport.threadStacks(), HangReport.deadlockedThreadNames()),
    RuntimeWatch.print,
    RuntimeWatch.abortRun,
    TestHangBound.Overdue.inProperty(TestHangBound.OverdueProperty),
    1.minute,
    Some(5.seconds)
  )

  final private case class Key(suiteId: String, testName: String)

  /** @param threadInSuite
    *   a live thread had the test's name then. A test that completes on another thread (an asynchronous one) has none,
    *   and nothing its thread does later says it ended.
    */
  final private case class Interrupt(atNanos: Long, threadInSuite: Boolean)

  final private case class Running(
      suiteName: String,
      suiteClassName: Option[String],
      testName: String,
      thread: String,
      startedNanos: Long,
      pausedAtStartMillis: Long,
      interrupted: Option[Interrupt]
  ):
    def label: String = s"$suiteName: $testName"

    def pastBound: String = s"$label ran past its ${boundFor(suiteClassName).toSeconds} s bound"

    def returnedFrom(threadName: String): Boolean = thread == threadName && interrupted.exists(_.threadInSuite)

  private val running = AtomicReference(Map.empty[Key, Running])

  /** Interrupted tests a check took to have ended because their thread was gone. Their result can still be on its way:
    * ScalaTest passes events on from a queue, so the thread can end before its test's failure reaches a reporter, and
    * that failure must still take the test off the overdue list (#2559).
    */
  private val endedUnreported = AtomicReference(Map.empty[Key, Running])
  private val checker         = AtomicReference(Option.empty[ScheduledExecutorService])

  /** Held while a test is marked interrupted and its interrupt recorded, and while one stops being watched: a result
    * that arrives mid-interrupt would otherwise be recorded first, emitting its line before the interrupt's and, for a
    * failure, leaving the test overdue (#3032).
    */
  private val transition = Object()

  override def apply(event: Event): Unit = event match
    case started: TestStarting =>
      val _ = stopWatching((_, test) => test.returnedFrom(started.threadName), Ending.WithoutFailing)
      running.updateAndGet(
        _.updated(
          Key(started.suiteId, started.testName),
          Running(
            started.suiteName,
            started.suiteClassName,
            started.testName,
            started.threadName,
            nanoTime(),
            paused.millis(),
            None
          )
        )
      )
      startTicking()
    case done: TestSucceeded  => ended(is(done.suiteId, done.testName), Ending.WithoutFailing)
    case done: TestCanceled   => ended(is(done.suiteId, done.testName), Ending.WithoutFailing)
    case done: TestPending    => ended(is(done.suiteId, done.testName), Ending.WithoutFailing)
    case done: TestFailed     => ended(is(done.suiteId, done.testName), Ending.Failed)
    case done: SuiteCompleted => ended((key, _) => key.suiteId == done.suiteId, Ending.WithoutFailing)
    case done: SuiteAborted   => ended((key, _) => key.suiteId == done.suiteId, Ending.Failed)
    case _                    => ()

  /** False only once every test it stopped watching has had its line emitted: stopping and emitting share `transition`,
    * and a caller that reads what was emitted once this is false must not find a line still to come.
    */
  def isWatching: Boolean = transition.synchronized(running.get.nonEmpty)

  /** Stops the checks; ScalaTest disposes a reporter when the run ends. */
  def dispose(): Unit = checker.getAndSet(None).foreach(_.shutdownNow())

  private enum Ending:
    case Failed, WithoutFailing

  private def is(suiteId: String, testName: String): (Key, Running) => Boolean =
    (key, _) => key == Key(suiteId, testName)

  /** A result reported for the tests `which` picks: those still watched stop being watched, and a failure takes one a
    * check already took to have ended off the overdue list too.
    */
  private def ended(which: (Key, Running) => Boolean, ending: Ending): Unit =
    stopWatching(which, ending)
    val before = endedUnreported.getAndUpdate(_.filterNot(which(_, _)))
    if ending == Ending.Failed then before.filter(which(_, _)).values.foreach(test => overdue.failed(test.pastBound))

  private def stopWatching(ended: (Key, Running) => Boolean, ending: Ending): Map[Key, Running] =
    transition.synchronized(stoppedWatching(ended, ending))

  private def stoppedWatching(ended: (Key, Running) => Boolean, ending: Ending): Map[Key, Running] =
    val before    = running.getAndUpdate(_.filterNot(ended(_, _)))
    val stopped   = before.filter(ended(_, _))
    val now       = nanoTime()
    val pausedNow = paused.millis()
    stopped.values.foreach { test =>
      HangBound
        .allowance((pausedNow - test.pausedAtStartMillis).millis, s"${test.label} on ${test.thread}")
        .foreach(emit)
    }
    for
      test  <- stopped.values
      since <- test.interrupted
    do
      ending match
        case Ending.Failed => overdue.failed(test.pastBound)
        case Ending.WithoutFailing =>
          emit(
            s"[TEST-HANG] ${test.pastBound} and ended within ${(now - since.atNanos).nanos.toSeconds} s of its " +
              "interrupt without failing; the run fails for it when it ends"
          )
    stopped

  private def startTicking(): Unit =
    period.foreach { every =>
      if checker.get.isEmpty then
        val scheduler = Executors.newSingleThreadScheduledExecutor { task =>
          val thread = Thread(task, TestHangBoundReporter.CheckerThread)
          thread.setDaemon(true)
          thread
        }
        if checker.compareAndSet(None, Some(scheduler)) then
          scheduler.scheduleWithFixedDelay(
            () =>
              Try(check()); ()
            ,
            every.toMillis,
            every.toMillis,
            TimeUnit.MILLISECONDS
          )
          ()
        else
          // Another event started the checks first.
          val _ = scheduler.shutdownNow()
    }

  /** Looks at every test now running: interrupts the overdue, aborts the run for one that outlived its interrupt. */
  def check(): Unit =
    val now       = nanoTime()
    val pausedNow = paused.millis()
    running.get.foreach { (key, test) =>
      val unpaused = (now - test.startedNanos).nanos - (pausedNow - test.pausedAtStartMillis).millis
      test.interrupted match
        case None if unpaused >= boundFor(test.suiteClassName)         => interruptOverdue(key, test, unpaused, now)
        case Some(since) if since.threadInSuite && !alive(test.thread) =>
          // Recorded before it stops being watched, so a failure arriving in between finds it in one place or both.
          endedUnreported.updateAndGet(_.updated(key, test))
          val _ = stopWatching((watched, _) => watched == key, Ending.WithoutFailing)
        case Some(since) if (now - since.atNanos).nanos >= grace => abortStuck(test)
        case _                                                   => ()
    }

  private def interruptOverdue(key: Key, test: Running, unpaused: FiniteDuration, now: Long): Unit =
    val since = Interrupt(now, alive(test.thread))
    val recorded = transition.synchronized {
      val marked = running.updateAndGet(_.updatedWith(key)(_.map(_.copy(interrupted = Some(since)))))
      if marked.contains(key) then
        overdue.interrupted(test.pastBound)
        emit(
          report(
            s"[TEST-HANG] ${test.label} has run for ${unpaused.toSeconds} s without the JVM paused, past its " +
              s"${boundFor(test.suiteClassName).toSeconds} s bound; interrupting ${test.thread}"
          )
        )
      marked.contains(key)
    }
    if recorded then interrupt(test.thread)

  private def abortStuck(test: Running): Unit =
    val cause = s"[TEST-HANG] ${test.label} is still running ${grace.toSeconds} s after it was interrupted"
    emit(report(cause))
    abort(cause)

end TestHangBoundReporter

object TestHangBoundReporter:
  val CheckerThread = "test-hang-bound"
