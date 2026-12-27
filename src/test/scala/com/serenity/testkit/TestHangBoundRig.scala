package com.serenity.testkit

import java.util.concurrent.atomic.{AtomicLong, AtomicReference}
import java.util.concurrent.{ConcurrentHashMap, ConcurrentLinkedQueue}

import scala.annotation.tailrec
import scala.concurrent.duration.*

import org.scalatest.events.{
  Ordinal,
  SuiteAborted,
  SuiteCompleted,
  TestCanceled,
  TestFailed,
  TestStarting,
  TestSucceeded
}

/** A reporter on a clock the spec moves by hand; everything it does is recorded. */
final private[testkit] class TestHangBoundRig(
    bound: FiniteDuration,
    grace: FiniteDuration,
    boundFor: Option[String] => FiniteDuration
):
  val nanos       = AtomicLong(0L)
  val pausedMs    = AtomicLong(0L)
  val interrupted = ConcurrentLinkedQueue[String]()
  val emitted     = ConcurrentLinkedQueue[String]()
  val aborted     = ConcurrentLinkedQueue[String]()
  val overdue     = ConcurrentLinkedQueue[String]()
  val left        = ConcurrentHashMap.newKeySet[String]()
  val others      = ConcurrentLinkedQueue[Thread]()

  private val whileInterrupting = AtomicReference(Option.empty[() => Unit])

  private val ledger = new TestHangBound.Overdue:
    def interrupted(test: String): Unit =
      whileInterrupting.getAndSet(None).foreach(_())
      overdue.add(test); ()
    def failed(test: String): Unit =
      overdue.remove(test); ()

  val reporter = TestHangBoundReporter(
    boundFor,
    () => nanos.get,
    () => pausedMs.get,
    thread => interrupted.add(thread) && !left.contains(thread),
    thread => !left.contains(thread),
    alert => s"REPORT $alert",
    emitted.add(_),
    aborted.add(_),
    ledger,
    grace,
    None
  )

  /** The thread is no longer running its suite: ScalaTest has given it its own name back, or it has ended. */
  def leavesItsSuite(thread: String = "ScalaTest-running-SomeSpec"): Unit =
    left.add(thread)
    ()

  def advance(by: FiniteDuration): Unit = nanos.addAndGet(by.toNanos)

  def starts(test: String, suite: String = "SomeSpec", thread: String = "ScalaTest-running-SomeSpec"): Unit =
    reporter(TestStarting(Ordinal(0), suite, suite, Some(s"com.serenity.$suite"), test, test, threadName = thread))

  def succeeds(test: String, suite: String = "SomeSpec"): Unit =
    reporter(TestSucceeded(Ordinal(0), suite, suite, Some(s"com.serenity.$suite"), test, test, Vector.empty))

  def fails(test: String, suite: String = "SomeSpec"): Unit =
    reporter(
      TestFailed(
        Ordinal(0),
        "failed",
        suite,
        suite,
        Some(s"com.serenity.$suite"),
        test,
        test,
        Vector.empty,
        Vector.empty
      )
    )

  def isCanceled(test: String, suite: String = "SomeSpec"): Unit =
    reporter(
      TestCanceled(Ordinal(0), "canceled", suite, suite, Some(s"com.serenity.$suite"), test, test, Vector.empty)
    )

  def completes(suite: String = "SomeSpec"): Unit =
    reporter(SuiteCompleted(Ordinal(0), suite, suite, Some(s"com.serenity.$suite")))

  def aborts(suite: String = "SomeSpec"): Unit =
    reporter(SuiteAborted(Ordinal(0), "aborted", suite, suite, Some(s"com.serenity.$suite")))

  /** Runs `result` on another thread while the reporter is recording the next interrupt, as ScalaTest's dispatcher can,
    * and lets the interrupt go on once that thread has finished or has to wait for the reporter.
    */
  def resultArrivesWhileInterrupting(result: => Unit): Unit =
    whileInterrupting.set(Some { () =>
      val other = Thread(() => result, "ScalaTest-dispatcher-SomeSpec")
      others.add(other)
      other.start()
      waitsOrEnds(other)
    })

  @tailrec private def waitsOrEnds(thread: Thread): Unit =
    thread.getState match
      case Thread.State.BLOCKED | Thread.State.WAITING | Thread.State.TERMINATED => ()
      case _ =>
        Thread.onSpinWait()
        waitsOrEnds(thread)

  def othersFinish(): Unit = others.forEach(_.join())

  def interruptsAtTheBound(): Unit =
    advance(bound + 1.second)
    reporter.check()
