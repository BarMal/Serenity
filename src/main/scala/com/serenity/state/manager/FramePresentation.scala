package com.serenity.state.manager

import scala.concurrent.duration.FiniteDuration

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*

/** The newest state a presented frame has shown, by the commit count of the model it drew, so work that would race the
  * writer's first sight of a state can wait until that state is on screen (#3225).
  */
final class FramePresentation private (shown: Ref[IO, FramePresentation.Shown]):

  /** A frame showing the model at `commits` commits, or a later one, is on screen. */
  def presented(commits: Long): IO[Unit] =
    shown.modify { current =>
      if commits <= current.commits then (current, IO.unit)
      else
        val (due, waiting) = current.waiters.partition(_.atLeast <= commits)
        (FramePresentation.Shown(commits, waiting), due.traverse_(_.signal.complete(()).void))
    }.flatten

  /** Completes once a frame showing `atLeast` commits or more has been presented, or `fallback` has passed without one:
    * a window that never presents, or a session with no window at all, is never held up for longer than that.
    */
  def awaitPresented(atLeast: Long, fallback: FiniteDuration): IO[Unit] =
    IO.deferred[Unit].flatMap { signal =>
      val waiter = FramePresentation.Waiter(atLeast, signal)
      shown.modify { current =>
        if current.commits >= atLeast then (current, IO.unit)
        else
          (
            current.copy(waiters = current.waiters :+ waiter),
            IO.race(signal.get, IO.sleep(fallback)).void.guarantee(forget(waiter))
          )
      }.flatten
    }

  /** How many waits are still open. */
  def waiting: IO[Int] = shown.get.map(_.waiters.size)

  private def forget(waiter: FramePresentation.Waiter): IO[Unit] =
    shown.update(current => current.copy(waiters = current.waiters.filterNot(_ eq waiter)))

object FramePresentation:

  final private case class Waiter(atLeast: Long, signal: Deferred[IO, Unit])

  final private case class Shown(commits: Long, waiters: Vector[Waiter])

  def create: IO[FramePresentation] = IO(unsafe())

  /** For an owner that builds it with itself, as the operation boundary does. */
  def unsafe(): FramePresentation = new FramePresentation(Ref.unsafe[IO, Shown](Shown(-1L, Vector.empty)))
