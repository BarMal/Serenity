package com.serenity.state.effects

import scala.concurrent.duration.FiniteDuration

import cats.effect.IO

/** The time debounced lane work is due by, and the wait for it (#1928). The runtime's clock in production; a spec can
  * hand the state manager one it advances itself, so a debounce depends on the time it passes rather than on how fast
  * its runner happens to be.
  */
trait DelayClock:
  def now: IO[FiniteDuration]
  def sleep(duration: FiniteDuration): IO[Unit]

object DelayClock:

  val real: DelayClock = new DelayClock:
    val now: IO[FiniteDuration]                   = IO.monotonic
    def sleep(duration: FiniteDuration): IO[Unit] = IO.sleep(duration)
