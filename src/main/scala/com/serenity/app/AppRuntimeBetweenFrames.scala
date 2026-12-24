package com.serenity.app

import scala.concurrent.duration.*

import cats.effect.{Deferred, IO}

/** When the frontend's between-frames work runs once the first frame is shown. */
object AppRuntimeBetweenFrames:

  /** How long the first frame stays up with no input before that work runs. Started at once, it held up a keystroke
    * made in the first tens of milliseconds, whose frame would have done the work anyway (#2422); a person's first key
    * comes later than this.
    */
  val QuietBeforeBetweenFrames: FiniteDuration = 250.millis

  /** Starts `work` in the background once the first frame has been up for [[QuietBeforeBetweenFrames]], and drops it if
    * `firstInput` completes before then. Nothing waits for it, and its failure is left for the frames to meet again.
    */
  def unlessInputFirst(firstInput: Deferred[IO, Unit], work: IO[Unit]): IO[Unit] =
    IO.race(firstInput.get, IO.sleep(QuietBeforeBetweenFrames))
      .flatMap(_.fold(_ => IO.unit, _ => work))
      .attempt
      .start
      .void
