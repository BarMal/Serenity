package com.serenity.ui.sdl

import cats.effect.std.Queue
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import fs2.{Chunk, Stream}

/** The events published and not yet read, at most `limit` of them; past that the oldest go. A run of pointer moves
  * counts as one, the latest, so the pointer never pushes out a key, and a reader that was busy is not walked through
  * where the pointer has been. For one reader.
  */
final private[sdl] class SdlEventBacklog private (
    limit: Int,
    waiting: Ref[IO, Vector[SdlEvent.Stamped]],
    arrived: Queue[IO, Unit]
):
  import SdlEventBacklog.*

  /** Never waits. */
  def offer(event: SdlEvent.Stamped): IO[Unit] =
    waiting.update(appended(_, event).takeRight(limit)) *> arrived.offer(())

  /** Everything waiting, as one chunk, as soon as there is anything. */
  def events: Stream[IO, SdlEvent.Stamped] =
    Stream
      .repeatEval(IO.uncancelable(poll => poll(arrived.take) *> waiting.getAndSet(Vector.empty)))
      .flatMap(events => Stream.chunk(Chunk.from(events)))

private[sdl] object SdlEventBacklog:

  def create(limit: Int): IO[SdlEventBacklog] =
    // One slot that drops: it says that something waits, not how much.
    (Ref.of[IO, Vector[SdlEvent.Stamped]](Vector.empty), Queue.dropping[IO, Unit](1))
      .mapN(new SdlEventBacklog(limit, _, _))

  private def appended(waiting: Vector[SdlEvent.Stamped], next: SdlEvent.Stamped): Vector[SdlEvent.Stamped] =
    (waiting.lastOption.map(_.event), next.event) match
      case (Some(SdlEvent.MouseMotion(_, _, earlierX, earlierY)), SdlEvent.MouseMotion(x, y, deltaX, deltaY)) =>
        val merged = next.copy(event = SdlEvent.MouseMotion(x, y, earlierX + deltaX, earlierY + deltaY))
        waiting.updated(waiting.size - 1, merged)
      case _ => waiting :+ next
