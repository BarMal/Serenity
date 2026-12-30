package com.serenity.testkit

import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.state.effects.DelayClock
import fs2.concurrent.SignallingRef

/** A [[DelayClock]] that moves only when a spec advances it, so debounced work falls due at the time the spec says and
  * never because its runner was slow.
  */
final class ManualDelayClock private (time: SignallingRef[IO, FiniteDuration]) extends DelayClock:

  def now: IO[FiniteDuration] = time.get

  def sleep(duration: FiniteDuration): IO[Unit] =
    time.get.flatMap(start => time.waitUntil(_ >= start + duration))

  def advance(by: FiniteDuration): IO[Unit] = time.update(_ + by)

object ManualDelayClock:

  def create: IO[ManualDelayClock] = SignallingRef.of[IO, FiniteDuration](0.nanos).map(new ManualDelayClock(_))
