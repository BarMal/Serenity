package com.serenity.io

import java.nio.file.Path

import scala.concurrent.duration.FiniteDuration

import cats.effect.kernel.Outcome
import cats.effect.{Fiber, IO, Ref}
import cats.syntax.all.*
import com.serenity.state.models.{Buffer, BufferId}

/** One document read ahead of the open that will ask for it: the file a launch names, read and decoded while the fonts
  * and window come up instead of after them (#2422). The open takes the result only if the file's stamp is still the
  * one it had, old enough to stand in for its content, when the read began; otherwise it reads the file itself. Either
  * way it gets what an open without the read ahead gets, a failure included.
  *
  * A read ahead is taken once. [[release]] stops and drops one nobody took, so a launch whose first open is another
  * file does not keep the document in memory.
  */
final class DocumentPrefetch private (
    clock: IO[FiniteDuration],
    attributes: FileStamp.Attributes,
    slot: Ref[IO, Option[DocumentPrefetch.Pending]]
):
  import DocumentPrefetch.Pending

  /** Starts `load` for `path`, for the buffer `bufferId`, replacing any read ahead already started. */
  def start(path: Path, bufferId: BufferId, load: IO[Buffer]): IO[Unit] =
    FileStamp.observe(path, clock, attributes).flatMap {
      case Some(observed) if observed.vouches =>
        load.attempt.start
          .flatMap(reading => slot.getAndSet(Some(Pending(key(path), bufferId, observed.stamp, reading))).flatMap(stop))
      case _ => IO.unit
    }

  /** What `load` gives for `path`: the read ahead's result if it was read from the file as it still is, else `load`. */
  def loaded(path: Path, bufferId: BufferId, load: IO[Buffer]): IO[Buffer] =
    slot
      .modify {
        case Some(pending) if pending.path == key(path) && pending.bufferId == bufferId => (None, Some(pending))
        case unchanged                                                                  => (unchanged, None)
      }
      .flatMap {
        case None => load
        case Some(pending) =>
          FileStamp.observe(path, clock, attributes).flatMap {
            case Some(now) if now.stamp == pending.stamp =>
              pending.reading.join.flatMap {
                case Outcome.Succeeded(result) => result.flatMap(IO.fromEither)
                case _                         => load
              }
            case _ => pending.reading.cancel >> load
          }
      }

  /** Stops and drops a read ahead nobody has taken. */
  def release: IO[Unit] = slot.getAndSet(None).flatMap(stop)

  private def stop(pending: Option[Pending]): IO[Unit] = pending.traverse_(_.reading.cancel)

  private def key(path: Path): Path = path.toAbsolutePath.normalize

object DocumentPrefetch:

  final private case class Pending(
      path: Path,
      bufferId: BufferId,
      stamp: FileStamp,
      reading: Fiber[IO, Throwable, Either[Throwable, Buffer]]
  )

  def apply(
    clock: IO[FiniteDuration] = IO.realTime,
    attributes: FileStamp.Attributes = FileStamp.filesystem
  ): DocumentPrefetch =
    new DocumentPrefetch(clock, attributes, Ref.unsafe(None))
