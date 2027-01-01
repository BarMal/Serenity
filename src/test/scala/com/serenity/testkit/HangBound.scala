package com.serenity.testkit

import java.lang.management.ManagementFactory
import java.util.concurrent.TimeoutException

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.unsafe.IORuntime

/** How long a spec lets a program run before it calls it hung.
  *
  * The bound is measured in time the JVM was running: a program is given [[Default]] plus however long the JVM was
  * stopped, so a long pause on a loaded runner cannot fail a program that was about to finish. A program that never
  * finishes still fails once its un-paused time reaches the bound. An allowance over [[AnnouncedAllowance]] is
  * announced with the thread it went to, so a stall of our own making is seen in the log rather than absorbed.
  */
object HangBound:

  val Default: FiniteDuration = 10.seconds

  val AnnouncedAllowance: FiniteDuration = 250.millis

  /** The announcement of an allowance over [[AnnouncedAllowance]], or `None`. */
  def allowance(granted: FiniteDuration, to: String): Option[String] =
    Option.when(granted > AnnouncedAllowance)(s"[HANG-BOUND] allowed ${granted.toMillis} ms of JVM stall to $to")

  /** Milliseconds the JVM has spent stopped since it started; never decreases. */
  trait PausedTime:
    def millis(): Long

  object PausedTime:

    /** The stop-the-world collectors' accumulated time. A concurrent collector's beans ("G1 Concurrent GC", "ZGC
      * Cycles") count work done beside the program, which is not a pause.
      */
    val collectors: PausedTime = () =>
      ManagementFactory.getGarbageCollectorMXBeans.asScala
        .filterNot(bean => bean.getName.contains("Concurrent") || bean.getName.contains("Cycles"))
        .map(_.getCollectionTime)
        .filter(_ >= 0L)
        .sum

    /** The time the whole JVM stalled, as the [[StallSampler]] measures it: collections, a safepoint one thread kept
      * waiting, a host that did not run the process.
      */
    val stalls: PausedTime = () => StallSampler.stalledMillis()

    def larger(one: PausedTime, other: PausedTime): PausedTime = () => math.max(one.millis(), other.millis())

    /** The collectors' count alone misses a stall with little collection in it: 3.7 s of time-to-safepoint beside 47 ms
      * of work (#3378).
      */
    val jvm: PausedTime = larger(collectors, stalls)

  /** `program`'s result, or a `TimeoutException` once it has run for `bound` of un-paused time; the program is
    * cancelled then. An exception the program raises itself reaches the caller as it is.
    */
  def within[A](
    program: IO[A],
    bound: FiniteDuration = Default,
    paused: PausedTime = PausedTime.jvm,
    poll: FiniteDuration = 25.millis,
    announce: String => Unit = RuntimeWatch.print
  ): IO[A] =
    finished(program, bound, paused, poll, announce, Thread.currentThread.getName).flatMap {
      case Some(result) => IO.pure(result)
      case None => IO.raiseError(TimeoutException(s"still running after ${bound.toMillis} ms of un-paused time"))
    }

  /** A deadline kept in un-paused time, for code that takes its deadline as a [[com.serenity.app.TimeoutPolicy]]: the
    * budget stays what the code asks for, and only the time the JVM was stopped is added to it.
    */
  def policy(
    paused: PausedTime = PausedTime.jvm,
    poll: FiniteDuration = 25.millis,
    announce: String => Unit = RuntimeWatch.print
  ): com.serenity.app.TimeoutPolicy =
    val caller = Thread.currentThread.getName
    new com.serenity.app.TimeoutPolicy:
      def within[A](program: IO[A], budget: FiniteDuration, onExpiry: IO[A]): IO[A] =
        finished(program, budget, paused, poll, announce, caller).flatMap(_.fold(onExpiry)(IO.pure))

  /** The same, as `Some(result)` or `None` for a program that did not finish. */
  def unsafeRunTimed[A](
    program: IO[A],
    bound: FiniteDuration = Default,
    paused: PausedTime = PausedTime.jvm,
    poll: FiniteDuration = 25.millis,
    announce: String => Unit = RuntimeWatch.print
  )(using IORuntime): Option[A] =
    finished(program, bound, paused, poll, announce, Thread.currentThread.getName).unsafeRunSync()

  private def finished[A](
    program: IO[A],
    bound: FiniteDuration,
    paused: PausedTime,
    poll: FiniteDuration,
    announce: String => Unit,
    caller: String
  ): IO[Option[A]] =
    IO.monotonic.flatMap { started =>
      val pausedAtStart = paused.millis()
      val expired: IO[Boolean] = IO.monotonic.map { now =>
        val elapsed = (now - started).toMillis
        elapsed - (paused.millis() - pausedAtStart) >= bound.toMillis
      }
      val watchdog: IO[Unit] = (IO.sleep(poll) >> expired).iterateUntil(identity).void
      val announced: IO[Unit] =
        IO(allowance((paused.millis() - pausedAtStart).millis, caller).foreach(announce))
      IO.race(program, watchdog).map(_.left.toOption).guarantee(announced)
    }
