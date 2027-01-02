package com.serenity.testkit

import java.nio.file.{Files, Paths}
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, LinkedBlockingQueue, TimeUnit}

import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.events.{Event, SuiteAborted, SuiteCompleted, TestCanceled, TestFailed, TestSucceeded}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{Args, DoNotDiscover, Reporter}

class TestHangBoundSpec extends AnyFlatSpec with Matchers:

  private val bound = 5.minutes
  private val grace = 1.minute

  private def newRig(boundFor: Option[String] => FiniteDuration = _ => bound) = TestHangBoundRig(bound, grace, boundFor)

  "A test inside its bound" should "be left alone" in {
    val rig = newRig()
    rig.starts("finishes in time")
    rig.advance(bound - 1.second)
    rig.reporter.check()
    rig.interrupted shouldBe empty
    rig.emitted shouldBe empty
  }

  "A test past its bound" should "be interrupted on its own thread, with the test named in the report" in {
    val rig = newRig()
    rig.starts("never finishes", suite = "HangingSpec", thread = "ScalaTest-running-HangingSpec")
    rig.advance(bound + 1.second)
    rig.reporter.check()
    rig.interrupted.asScala.toList shouldBe List("ScalaTest-running-HangingSpec")
    val report = rig.emitted.asScala.mkString("\n")
    report should include("HangingSpec")
    report should include("never finishes")
    report should include("REPORT")
  }

  it should "be interrupted once, not again on every check" in {
    val rig = newRig()
    rig.starts("never finishes")
    rig.advance(bound + 1.second)
    rig.reporter.check()
    rig.advance(10.seconds)
    rig.reporter.check()
    rig.interrupted.size shouldBe 1
    rig.emitted.size shouldBe 1
  }

  it should "not be interrupted once it has finished" in {
    val rig = newRig()
    rig.starts("slow but finishes")
    rig.advance(bound - 1.second)
    rig.succeeds("slow but finishes")
    rig.advance(1.hour)
    rig.reporter.check()
    rig.interrupted shouldBe empty
  }

  it should "count only the time the JVM was running, so a collector pause cannot fail it" in {
    val rig = newRig()
    rig.starts("paused by the collector")
    rig.advance(bound + 1.minute)
    rig.pausedMs.set(2.minutes.toMillis)
    rig.reporter.check()
    rig.interrupted shouldBe empty
    rig.advance(2.minutes)
    rig.reporter.check()
    rig.interrupted.size shouldBe 1
  }

  "A test the JVM stalled under for over 250 ms" should "have the allowance logged with its name and thread" in {
    val rig = newRig()
    rig.starts("stalled under")
    rig.pausedMs.set(400L)
    rig.succeeds("stalled under")
    val line = rig.emitted.asScala.toList
    line should have size 1
    line.head should (include("[HANG-BOUND]") and include("400 ms") and include("stalled under") and
      include("ScalaTest-running-SomeSpec"))
  }

  it should "use the bound its suite is registered with" in {
    val rig = newRig(suite => if suite.contains("com.serenity.LongSpec") then 15.minutes else bound)
    rig.starts("long", suite = "LongSpec")
    rig.starts("ordinary", suite = "OtherSpec", thread = "ScalaTest-running-OtherSpec")
    rig.advance(bound + 1.second)
    rig.reporter.check()
    rig.interrupted.asScala.toList shouldBe List("ScalaTest-running-OtherSpec")
  }

  "A test that ignores the interrupt" should "abort the run naming it once the grace has passed" in {
    val rig = newRig()
    rig.starts("uninterruptible", suite = "StuckSpec")
    rig.advance(bound + 1.second)
    rig.reporter.check()
    rig.advance(grace - 1.second)
    rig.reporter.check()
    rig.aborted shouldBe empty
    rig.advance(2.seconds)
    rig.reporter.check()
    rig.aborted.size shouldBe 1
    rig.aborted.peek should (include("StuckSpec") and include("uninterruptible"))
  }

  it should "not abort a test that stopped after the interrupt" in {
    val rig = newRig()
    rig.starts("interruptible")
    rig.advance(bound + 1.second)
    rig.reporter.check()
    rig.succeeds("interruptible")
    rig.advance(grace + 1.minute)
    rig.reporter.check()
    rig.aborted shouldBe empty
  }

  "A test interrupted at its bound" should "be overdue from then on, so a run that ends first still fails for it" in {
    val rig = newRig()
    rig.starts("ran on through the interrupt", suite = "SlowSpec")
    rig.interruptsAtTheBound()
    rig.overdue.size shouldBe 1
    rig.overdue.peek should (include("SlowSpec") and include("ran on through the interrupt"))
    rig.overdue.peek should include(s"${bound.toSeconds} s bound")
  }

  it should "stay overdue, never become a pass, when it then succeeds" in {
    val rig = newRig()
    rig.starts("slow but finishes", suite = "SlowSpec")
    rig.interruptsAtTheBound()
    rig.advance(49.seconds)
    rig.succeeds("slow but finishes", suite = "SlowSpec")
    rig.overdue.size shouldBe 1
    rig.overdue.peek should (include("SlowSpec") and include("slow but finishes"))
    rig.emitted.asScala.toList.last should (include("[TEST-HANG]") and include("slow but finishes"))
    rig.emitted.asScala.toList.last should (include("49 s") and include("without failing"))
    rig.aborted shouldBe empty
  }

  it should "stay overdue when it is then cancelled, which no run counts as a failure" in {
    val rig = newRig()
    rig.starts("cancels late")
    rig.interruptsAtTheBound()
    rig.isCanceled("cancels late")
    rig.overdue.size shouldBe 1
    rig.overdue.peek should include("cancels late")
  }

  it should "no longer be overdue once it has failed under its own name" in {
    val rig = newRig()
    rig.starts("fails at the interrupt")
    rig.interruptsAtTheBound()
    rig.fails("fails at the interrupt")
    rig.overdue shouldBe empty
    rig.emitted.size shouldBe 1
    rig.advance(grace + 1.minute)
    rig.reporter.check()
    rig.aborted shouldBe empty
  }

  "A result that arrives while its test is being interrupted" should "be told after the interrupt, not before it" in {
    val rig = newRig()
    rig.starts("ends as it is interrupted")
    rig.resultArrivesWhileInterrupting(rig.succeeds("ends as it is interrupted"))
    rig.interruptsAtTheBound()
    rig.othersFinish()
    rig.emitted.asScala.toList.map(_.contains("without failing")) shouldBe List(false, true)
    rig.overdue.size shouldBe 1
  }

  it should "take a failure off the overdue list, as a failure after the interrupt does" in {
    val rig = newRig()
    rig.starts("fails as it is interrupted")
    rig.resultArrivesWhileInterrupting(rig.fails("fails as it is interrupted"))
    rig.interruptsAtTheBound()
    rig.othersFinish()
    rig.overdue shouldBe empty
  }

  "A test that ended inside its bound" should "never be overdue" in {
    val rig = newRig()
    rig.starts("in time")
    rig.advance(bound - 1.second)
    rig.succeeds("in time")
    rig.completes()
    rig.overdue shouldBe empty
    rig.emitted shouldBe empty
  }

  // ScalaTest hands a result to its reporters through a queue whose `put` throws when the calling thread's interrupt
  // flag is set, so the result of a test that ran on through its interrupt reaches no reporter (#2854).
  "A test whose result never arrives" should "be taken to have ended, not abort the run, once its thread has left the suite" in {
    val rig = newRig()
    rig.starts("ran on through the interrupt")
    rig.interruptsAtTheBound()
    rig.advance(49.seconds)
    rig.reporter.check()
    rig.emitted.size shouldBe 1
    rig.leavesItsSuite()
    rig.reporter.check()
    rig.emitted.size shouldBe 2
    rig.emitted.asScala.toList.last should (include("ran on through the interrupt") and include("49 s"))
    rig.advance(grace + 1.minute)
    rig.reporter.check()
    rig.emitted.size shouldBe 2
    rig.aborted shouldBe empty
    rig.overdue.size shouldBe 1
  }

  // The test's thread may end, or leave its suite, before ScalaTest's dispatcher has passed its result on: the result
  // is still on the queue when a check sees the thread gone (#2559, 2026-12-15).
  it should "no longer be overdue when its failure arrives after its thread was seen to leave the suite" in {
    val rig = newRig()
    rig.starts("fails at the interrupt, reported late")
    rig.interruptsAtTheBound()
    rig.leavesItsSuite()
    rig.reporter.check()
    rig.overdue.size shouldBe 1

    rig.fails("fails at the interrupt, reported late")

    rig.overdue shouldBe empty
    rig.aborted shouldBe empty
  }

  it should "no longer be overdue when its suite's abort arrives after its thread was seen to leave the suite" in {
    val rig = newRig()
    rig.starts("aborts its suite, reported late")
    rig.interruptsAtTheBound()
    rig.leavesItsSuite()
    rig.reporter.check()

    rig.aborts()

    rig.overdue shouldBe empty
  }

  it should "stay overdue when what arrives after its thread left the suite is not a failure" in {
    val rig = newRig()
    rig.starts("passes, reported late")
    rig.interruptsAtTheBound()
    rig.leavesItsSuite()
    rig.reporter.check()

    rig.succeeds("passes, reported late")
    rig.completes()

    rig.overdue.size shouldBe 1
  }

  it should "not let a late failure of one test clear another's overdue entry" in {
    val rig = newRig()
    rig.starts("overruns and passes")
    rig.interruptsAtTheBound()
    rig.leavesItsSuite()
    rig.reporter.check()

    rig.fails("some other test")

    rig.overdue.size shouldBe 1
  }

  it should "be taken to have ended when its thread starts the suite's next test, which is watched in its turn" in {
    val rig = newRig()
    rig.starts("first, overruns")
    rig.interruptsAtTheBound()
    rig.starts("second")
    rig.emitted.asScala.toList.last should (include("first, overruns") and include("without failing"))
    rig.advance(grace + 1.second)
    rig.reporter.check()
    rig.aborted shouldBe empty
    rig.advance(bound)
    rig.reporter.check()
    rig.interrupted.size shouldBe 2
    rig.overdue.size shouldBe 2
    rig.overdue.asScala.toList.last should include("second")
  }

  it should "not be taken to have ended by a test starting on another thread" in {
    val rig = newRig()
    rig.starts("stuck", suite = "StuckSpec", thread = "ScalaTest-running-StuckSpec")
    rig.interruptsAtTheBound()
    rig.starts("unrelated", suite = "OtherSpec", thread = "ScalaTest-running-OtherSpec")
    rig.emitted.size shouldBe 1
    rig.advance(grace + 1.second)
    rig.reporter.check()
    rig.aborted.size shouldBe 1
    rig.aborted.peek should include("stuck")
  }

  it should "be taken to have ended when its suite completes" in {
    val rig = newRig()
    rig.starts("last in its suite")
    rig.interruptsAtTheBound()
    rig.completes()
    rig.emitted.asScala.toList.last should (include("last in its suite") and include("without failing"))
    rig.advance(grace + 1.minute)
    rig.reporter.check()
    rig.aborted shouldBe empty
    rig.overdue.size shouldBe 1
  }

  it should "still abort the run when no thread had the test's name at the interrupt, so nothing shows it returned" in {
    val rig = newRig()
    rig.leavesItsSuite()
    rig.starts("completes on another thread, or never")
    rig.interruptsAtTheBound()
    rig.advance(grace + 1.second)
    rig.reporter.check()
    rig.aborted.size shouldBe 1
    rig.aborted.peek should include("completes on another thread, or never")
  }

  "The tests overdue in a run" should "be kept one to a line for the build to read when the run ends, less those that failed" in {
    val property = s"serenity.test.overdueAtHangBound.${getClass.getSimpleName}"
    System.clearProperty(property)
    val overdue = TestHangBound.Overdue.inProperty(property)
    overdue.interrupted("FirstSpec: ran past its 300 s bound")
    overdue.interrupted("SecondSpec: ran past its 300 s bound")
    overdue.interrupted("ThirdSpec: ran past its 300 s bound")
    overdue.failed("SecondSpec: ran past its 300 s bound")
    Option(System.getProperty(property)).map(_.linesIterator.toList) shouldBe Some(
      List("FirstSpec: ran past its 300 s bound", "ThirdSpec: ran past its 300 s bound")
    )
    overdue.failed("FirstSpec: ran past its 300 s bound")
    overdue.failed("ThirdSpec: ran past its 300 s bound")
    Option(System.clearProperty(property)) shouldBe None
  }

  it should "be kept where build.sbt clears them before a run and fails the run for them after it" in {
    val build = Files.readString(Paths.get("build.sbt"))
    val named = s"\"${TestHangBound.OverdueProperty}\""
    build should include(s"Tests.Setup(() => { System.clearProperty($named); () })")
    build should include(s"Option(System.clearProperty($named)).foreach")
  }

  // A forked test JVM is started with sbt.ForkMain as its main class; a property set there never reaches the
  // Tests.Cleanup that reads the ledger in sbt's JVM, so the run would pass with tests overdue.
  it should "be in the JVM that runs the build, so tests must not be forked" in {
    sys.props.get("sun.java.command").getOrElse("") should not startWith "sbt.ForkMain"
  }

  "The bounds" should "default to five minutes, above the slowest single test measured on any runner" in {
    // Slowest single test: 53.3 s on Linux CI (#2557 audit); macOS runs about 3.4 times slower, so about 180 s.
    TestHangBound.Default shouldBe 5.minutes
  }

  it should "be the default for every suite, those that shape text on every font among them" in {
    TestHangBound.SuiteBounds shouldBe empty
    TestHangBound.boundFor(Some("com.serenity.ui.skia.FallbackLinesFirstSpec")) shouldBe TestHangBound.Default
    TestHangBound.boundFor(Some("com.serenity.SomeOtherSpec")) shouldBe TestHangBound.Default
    TestHangBound.boundFor(None) shouldBe TestHangBound.Default
  }

  it should "only name suites that exist, so a rename cannot silently drop an override" in
    TestHangBound.SuiteBounds.keys.foreach(name => Class.forName(name, false, getClass.getClassLoader))

  final private case class Watched(events: List[Event], emitted: List[String], overdue: List[String])

  /** Runs `suite` on a thread of its own, as ScalaTest does, under a reporter watching it with a short bound.
    *
    * Events reach the reporter as ScalaTest's `DispatchReporter` passes them on: the test's thread puts each one on a
    * `LinkedBlockingQueue` that another thread empties into the reporters, and an exception thrown by the `put` is
    * caught on the way back to the test (`CatchReporter`), so the event is dropped and the suite goes on.
    */
  private def runWatched(
    suite: org.scalatest.Suite,
    watchedBound: FiniteDuration,
    watchedGrace: FiniteDuration = 30.seconds,
    resultsAfterTheThreadEnds: Boolean = false,
    beforeEmit: String => Unit = _ => (),
    nanoTime: () => Long = () => System.nanoTime
  ): Watched =
    val events  = ConcurrentLinkedQueue[Event]()
    val emitted = ConcurrentLinkedQueue[String]()
    val overdue = ConcurrentLinkedQueue[String]()
    val ledger = new TestHangBound.Overdue:
      def interrupted(test: String): Unit =
        overdue.add(test); ()
      def failed(test: String): Unit =
        overdue.remove(test); ()
    val watcher = TestHangBoundReporter(
      _ => watchedBound,
      nanoTime,
      () => 0L,
      TestHangBound.interruptThread,
      TestHangBound.isLiveThread,
      alert => s"REPORT $alert",
      line =>
        beforeEmit(line)
        emitted.add(line); ()
      ,
      cause => emitted.add(s"ABORT $cause"),
      ledger,
      watchedGrace,
      Some(50.millis)
    )
    val queue = LinkedBlockingQueue[Option[Event]]()
    val done  = CountDownLatch(1)
    // With `resultsAfterTheThreadEnds`, a result waits until the suite's thread has ended and the reporter has stopped
    // watching the test, so it arrives after the thread is seen to be gone.
    def heldBack(event: Event): Unit =
      event match
        case _: TestFailed | _: TestSucceeded | _: TestCanceled | _: SuiteCompleted | _: SuiteAborted =>
          done.await(30, TimeUnit.SECONDS)
          AwaitCondition.awaitValue(IO(watcher.isWatching), 10.seconds)(!_).attempt.unsafeRunSync()
          ()
        case _ => ()
    val dispatch: Runnable = () =>
      Iterator.continually(queue.take()).takeWhile(_.isDefined).flatten.foreach { event =>
        if resultsAfterTheThreadEnds then heldBack(event)
        events.add(event)
        watcher(event)
      }
    val dispatcher = Thread(dispatch, "ScalaTest-dispatcher-Watched")
    dispatcher.setDaemon(true)
    dispatcher.start()
    val recorder: Reporter = event =>
      try queue.put(Some(event))
      catch case _: InterruptedException => ()
    val body: Runnable = () =>
      try suite.run(None, Args(recorder))
      finally done.countDown()
    val runner = Thread(body, "ScalaTest-running-Watched")
    runner.start()
    try
      done.await(30, TimeUnit.SECONDS) shouldBe true
      queue.put(None)
      dispatcher.join(30.seconds.toMillis)
      // A test the reporter never lets go of is the failure the callers look for in what it emitted.
      AwaitCondition.awaitValue(IO(watcher.isWatching), watchedGrace + 10.seconds)(!_).attempt.unsafeRunSync()
      Watched(events.asScala.toList, emitted.asScala.toList, overdue.asScala.toList)
    finally watcher.dispose()

  private def checkerThreads(): Int =
    Thread.getAllStackTraces.keySet.asScala.count(_.getName == TestHangBoundReporter.CheckerThread)

  "A test that hangs for ever" should "fail within the bound, with its name in the failure" in {
    val started = System.nanoTime()
    val watched = runWatched(HangingSuite(), 500.millis)
    val elapsed = (System.nanoTime() - started).nanos
    val failed  = watched.events.collect { case failure: TestFailed => failure }
    failed.map(_.testName) shouldBe List("A hanging suite should wait on an IO that never completes")
    elapsed should be < 20.seconds
    watched.emitted.mkString("\n") should include("wait on an IO that never completes")
    watched.emitted.mkString("\n") should not include "ABORT"
    watched.overdue shouldBe empty
  }

  it should "fail and not be overdue when its failure is reported only after its thread has ended" in {
    val watched = runWatched(HangingSuite(), 500.millis, resultsAfterTheThreadEnds = true)
    val failed  = watched.events.collect { case failure: TestFailed => failure }
    failed.map(_.testName) shouldBe List("A hanging suite should wait on an IO that never completes")
    watched.emitted.mkString("\n") should not include "ABORT"
    watched.overdue shouldBe empty
  }

  "A test that finishes inside the bound" should "pass, even one running most of the way to it" in {
    val watched = runWatched(NearBoundSuite(), 3.seconds)
    watched.events.collect { case failure: TestFailed => failure } shouldBe empty
    watched.events.collect { case ok: TestSucceeded => ok.testName } shouldBe List(
      "A slow suite should sleep most of the bound"
    )
    watched.emitted shouldBe empty
    watched.overdue shouldBe empty
  }

  "A test that runs past its bound and then finishes" should "not abort the run, and be overdue under its name" in {
    val watched = runWatched(OverrunningSuite(), 300.millis, watchedGrace = 5.seconds)
    // The result is lost as #2854 reports it: no reporter is told the first test ended.
    watched.events.collect { case ok: TestSucceeded => ok.testName } shouldBe List(
      "An overrunning suite should run a quick test afterwards"
    )
    watched.emitted.mkString("\n") should not include "ABORT"
    watched.overdue.size shouldBe 1
    watched.overdue.mkString should include("An overrunning suite should ignore its interrupt and then finish")
    watched.emitted.last should (include("ignore its interrupt and then finish") and include("without failing"))
  }

  // The case of job 164150209091's neighbour, run 52908684047: a 3.3 s stall froze the test and its watcher alike, the
  // test's own deadline had passed when both resumed, and it finished before the watcher could interrupt it.
  it should "still be interrupted when a stall carries the clock past the test's own running time" in {
    val offset = AtomicLong(0L)
    val clock  = () => System.nanoTime + offset.get
    val stall = () =>
      offset.addAndGet(3.seconds.toNanos); ()
    val watched =
      runWatched(OverrunningLastSuite(clock, stall), 300.millis, watchedGrace = 5.seconds, nanoTime = clock)
    watched.events.collect { case ok: TestSucceeded => ok.testName } shouldBe empty
    watched.overdue.size shouldBe 1
  }

  // The case of job 145629307809: one test in the suite, so nothing is reported after the result that was lost.
  it should "be taken to have ended when it was the last of its suite and the suite's thread has gone" in {
    val watched = runWatched(OverrunningLastSuite(), 300.millis, watchedGrace = 5.seconds)
    watched.events.collect { case ok: TestSucceeded => ok.testName } shouldBe empty
    watched.emitted.mkString("\n") should not include "ABORT"
    watched.emitted.last should (include("A suite whose last test overruns") and include("without failing"))
    watched.overdue.size shouldBe 1
    watched.overdue.mkString should include("A suite whose last test overruns should ignore its interrupt")
  }

  // The case of job 159534783466: the reporter stopped watching the test, the run read what it had emitted, and only
  // then did the reporter emit the test's line. However long that line takes to emit, watching ends after it.
  it should "have its line emitted before the reporter stops watching it" in {
    val watched = runWatched(
      OverrunningLastSuite(),
      300.millis,
      watchedGrace = 5.seconds,
      beforeEmit = line => if line.contains("without failing") then IO.sleep(200.millis).unsafeRunSync()
    )
    watched.emitted.last should (include("A suite whose last test overruns") and include("without failing"))
  }

  // Each checker thread left running takes a thread dump every 50 ms while a test it watches is interrupted, and those
  // safepoints load the very runs these tests time.
  "A watched run" should "leave no checker thread behind once its reporter is disposed" in {
    val before = checkerThreads()
    val _      = runWatched(QuickSuite(), 3.seconds)
    val after  = AwaitCondition.awaitValue(IO(checkerThreads()), 5.seconds)(_ <= before).attempt.unsafeRunSync()
    after.getOrElse(checkerThreads()) should be <= before
  }

end TestHangBoundSpec

@DoNotDiscover
private class QuickSuite extends AnyFlatSpec:
  "A quick suite" should "pass at once" in succeed

@DoNotDiscover
private class HangingSuite extends AnyFlatSpec:
  "A hanging suite" should "wait on an IO that never completes" in
    IO.never[Unit].unsafeRunSync()

@DoNotDiscover
private class NearBoundSuite extends AnyFlatSpec:
  "A slow suite" should "sleep most of the bound" in
    IO.sleep(2.seconds).unsafeRunSync()

@tailrec private def spinUntil(nanos: Long, clock: () => Long): Unit =
  if clock() < nanos then
    Thread.onSpinWait()
    spinUntil(nanos, clock)

@tailrec private def spinUntilInterrupted(cap: Long, clock: () => Long): Unit =
  if !Thread.currentThread.isInterrupted && clock() < cap then
    Thread.onSpinWait()
    spinUntilInterrupted(cap, clock)

/** Runs on through an interrupt, as a test in native code or a busy loop does: until the watcher has interrupted it,
  * then a little longer. Not to a deadline on the clock, which a stall can carry past before the watcher looks, so the
  * test finished uninterrupted (run 52908684047). The cap only keeps a broken watcher from holding the run.
  */
private def overrun(clock: () => Long, stall: () => Unit): Unit =
  val started = clock()
  stall()
  spinUntilInterrupted(started + 30.seconds.toNanos, clock)
  spinUntil(clock() + 200.millis.toNanos, clock)

@DoNotDiscover
private class OverrunningSuite extends AnyFlatSpec:
  "An overrunning suite" should "ignore its interrupt and then finish" in
    overrun(() => System.nanoTime, () => ())

  it should "run a quick test afterwards" in succeed

@DoNotDiscover
private class OverrunningLastSuite(clock: () => Long = () => System.nanoTime, stall: () => Unit = () => ())
    extends AnyFlatSpec:
  "A suite whose last test overruns" should "ignore its interrupt and then finish" in
    overrun(clock, stall)
