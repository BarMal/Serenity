package com.serenity.app

import scala.concurrent.duration.FiniteDuration

import cats.effect.IO

/** How a deadline is kept. The app keeps it on the wall clock; a spec can keep it in time the JVM was running, so a
  * stall on a loaded test runner is not taken for a slow start-up (#3378) while a slow start-up still fails.
  */
trait TimeoutPolicy:
  def within[A](program: IO[A], budget: FiniteDuration, onExpiry: IO[A]): IO[A]

object TimeoutPolicy:

  val wallClock: TimeoutPolicy = new TimeoutPolicy:
    def within[A](program: IO[A], budget: FiniteDuration, onExpiry: IO[A]): IO[A] = program.timeoutTo(budget, onExpiry)
