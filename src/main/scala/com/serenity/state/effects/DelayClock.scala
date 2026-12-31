package com.serenity.state.effects

import scala.concurrent.duration.FiniteDuration

import cats.effect.IO

/** The time debounced lane work is due by, and the wait for it (#1928). The runtime's clock in production; a spec can
  * hand the state manager one it advances itself, so a debounce depends on the time it passes rather than on how fast
  * its runner happens to be.
  */
trait DelayClock:
  def now: IO[FiniteDuration]

  /** Waits until [[now]] reaches `deadline`. An absolute time rather than a span, so a clock that moves between a
    * caller reading it and the wait beginning cannot carry the deadline along with it.
    */
  def sleepUntil(deadline: FiniteDuration): IO[Unit]

object DelayClock:

  val real: DelayClock = new DelayClock:
    val now: IO[FiniteDuration]                        = IO.monotonic
    def sleepUntil(deadline: FiniteDuration): IO[Unit] = IO.monotonic.flatMap(now => IO.sleep(deadline - now))
