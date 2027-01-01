package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicReference

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import fs2.Stream

/** Where the SDL thread's events go: each one is folded into the window's state, which the window host asks about, and
  * published on [[events]] for whoever reads input.
  *
  * What is published waits in an [[SdlEventBacklog]] of [[SdlEventHub.Backlog]] events. Publishing never waits, so a
  * reader that is slow, or that does not exist yet, cannot stop the pump or keep a resize or close request from being
  * seen; when it falls further behind than the backlog holds, it loses the oldest events, not the newest. [[events]] is
  * for one reader: two would split the events between them.
  */
final private[sdl] class SdlEventHub private (
    current: Ref[IO, GlWindowState],
    latest: AtomicReference[GlWindowState],
    closed: Deferred[IO, Unit],
    backlog: SdlEventBacklog
):

  private val watcher = new AtomicReference[(SdlEvent, Double) => IO[Unit]]((_, _) => IO.unit)

  /** Gives each later event, and the display scale read with it, to `follow` before it is published. There is one
    * watcher, the window's control; one that fails is reported and does not stop the pump.
    */
  def watch(follow: (SdlEvent, Double) => IO[Unit]): Unit = watcher.set(follow)

  def state: IO[GlWindowState] = current.get

  /** [[state]], read without waiting, for a thread that does not run `IO`. */
  def stateNow: GlWindowState = latest.get()

  /** The pixel size to lay out for after a resize or a scale change, once, until the next one. */
  def takeResize: IO[Option[(Int, Int)]] = current.modify(_.takeResize)

  /** Completes once a close request has been published. */
  def awaitClose: IO[Unit] = closed.get

  def events: Stream[IO, SdlEvent.Stamped] = backlog.events

  /** `scale` is the display scale read when the event arrived; it is used only if the event changed it. */
  def publish(stamped: SdlEvent.Stamped, scale: Double): IO[Unit] =
    current
      .updateAndGet(_.after(stamped.event, scale))
      .flatTap(now => IO(latest.set(now)))
      .flatTap(now => closed.complete(()).void.whenA(now.closeRequested))
      .productR(IO.defer(watcher.get()(stamped.event, scale)).handleErrorWith(reported))
      .productR(backlog.offer(stamped))

  private def reported(failure: Throwable): IO[Unit] = IO.executionContext.map(_.reportFailure(failure))

private[sdl] object SdlEventHub:

  val Backlog: Int = 1024

  def create(start: GlWindowState): IO[SdlEventHub] =
    (
      Ref.of[IO, GlWindowState](start),
      IO(new AtomicReference(start)),
      Deferred[IO, Unit],
      SdlEventBacklog.create(Backlog)
    )
      .mapN(new SdlEventHub(_, _, _, _))

  /** Publishes each batch `next` gives, which waits until there is one, until it is cancelled. */
  def pump(next: IO[SdlEventLoop.Batch], hub: SdlEventHub): IO[Nothing] =
    next.flatMap(batch => batch.events.traverse_(hub.publish(_, batch.scale))).foreverM
