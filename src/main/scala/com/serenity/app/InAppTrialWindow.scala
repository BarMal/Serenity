package com.serenity.app

import scala.concurrent.duration.*

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.app.RendererWorkload.{BurstAnswer, BurstWindow, Redraw, Step, Window}
import com.serenity.diagnostics.{FramePhase, FrameTimings, KeyLatency}

/** The window of a renderer trial timed by the app's own stamps, for a screen the pixel clock cannot read (#2618).
  *
  * A typed character or a page-down is answered by that keystroke's `key_to_screen` from the latency trace, the clock
  * `bench-laptop.sh` reads; a theme toggle by the frame timings' `input-to-paint`. A resize has no input for the app to
  * stamp, so it is left out and answers none without waiting. The stamps stop at the end of the draw cycle (the canvas
  * paint for the raster), and a key the trial submits has no OS-to-event-thread hop, so these are lower bounds.
  *
  * A key is submitted as real input arrives: without waiting for the window to take it or for earlier keys to paint,
  * its time starting when it is sent. A burst ([[bursts]]) relies on that, so that a key sent while the window is busy
  * waits in the window's queue, and the wait counts.
  */
object InAppTrialWindow:

  private val Poll = 5.millis

  /** `keyTimed` is told each key a step was timed by, its stages and splits after the step's kind (`kind=type` or
    * `kind=pagedown`), so a run can be read stage by stage and not only by its percentiles.
    */
  def apply(
    driver: RendererTrialWindow.Driver,
    timings: FrameTimings,
    timeout: FiniteDuration,
    keyTimed: String => IO[Unit] = _ => IO.unit
  ): Window =
    case Step.Type(char) =>
      answered(clearKeys(timings), driver.typeCharacter(char), keyMs(timings, "type", keyTimed), timeout)
    case Step.PageDown =>
      answered(clearKeys(timings), driver.pressPageDown, keyMs(timings, "pagedown", keyTimed), timeout)
    case Step.FullRedraw(Redraw.ThemeToggle) =>
      answered(clearFrames(timings), driver.toggleTheme, frameMs(timings), timeout)
    case Step.FullRedraw(Redraw.Resize) => IO.pure(None)

  /** Answers a burst from the latency trace: every key of it, gathered as they paint until all have or `timeout` has
    * passed since the first was sent. The last key is the one sent last; the drain runs from the first send to the poll
    * that found the last paint.
    */
  def bursts(driver: RendererTrialWindow.Driver, timings: FrameTimings, timeout: FiniteDuration): BurstWindow =
    (keys, spacing) =>
      def gathered(have: Vector[KeyLatency], deadline: FiniteDuration): IO[Vector[KeyLatency]] =
        IO(have ++ timings.keyLatency.drain().keys).flatMap { all =>
          if all.size >= keys.length then IO.pure(all)
          else
            IO.monotonic.flatMap(now =>
              if now >= deadline then IO.pure(all) else IO.sleep(BurstPoll) *> gathered(all, deadline)
            )
        }
      for
        _       <- clearKeys(timings)
        started <- IO.monotonic
        _       <- keys.toList.traverse_(key => driver.typeCharacter(key) *> IO.sleep(spacing))
        painted <- gathered(Vector.empty, started + timeout)
        ended   <- IO.monotonic
      yield Option.when(painted.size >= keys.length)(painted).flatMap(_.maxByOption(_.seq)).map { last =>
        BurstAnswer(
          lastKeyMs = last.keyToScreenNanos / 1_000_000.0,
          worstKeyMs = painted.map(_.keyToScreenNanos).foldLeft(0L)(_ max _) / 1_000_000.0,
          drainMs = (ended - started).toNanos / 1_000_000.0
        )
      }

  private val BurstPoll = 1.millis

  private def clearKeys(timings: FrameTimings): IO[Unit]   = IO(timings.keyLatency.drain()).void
  private def clearFrames(timings: FrameTimings): IO[Unit] = IO(timings.drain()).void

  private def keyMs(timings: FrameTimings, kind: String, keyTimed: String => IO[Unit]): IO[Option[Double]] =
    IO(timings.keyLatency.drain().keys)
      .flatTap(_.traverse_(key => keyTimed(s"kind=$kind ${key.logLine}")))
      .map(keys => keys.map(_.keyToScreenNanos).maxOption.map(_ / 1_000_000.0))

  private def frameMs(timings: FrameTimings): IO[Option[Double]] =
    IO(timings.drain().phases.get(FramePhase.InputToPaint).map(_.maxMs))

  /** Clears what an earlier step left, runs the trigger, then reads until there is an answer or `timeout` has passed,
    * the trigger's own time counting against it.
    */
  private def answered(
    clear: IO[Unit],
    trigger: IO[Unit],
    read: IO[Option[Double]],
    timeout: FiniteDuration
  ): IO[Option[Double]] =
    def poll(deadline: FiniteDuration): IO[Option[Double]] =
      read.flatMap {
        case some @ Some(_) => IO.pure(some)
        case None =>
          IO.monotonic.flatMap(now => if now >= deadline then IO.pure(None) else IO.sleep(Poll) *> poll(deadline))
      }
    for
      _         <- clear
      started   <- IO.monotonic
      triggered <- trigger.as(true).timeoutTo(timeout, IO.pure(false))
      answer    <- if triggered then poll(started + timeout) else IO.pure(None)
    yield answer
