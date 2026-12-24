package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.FiniteDuration

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.io.FileStamp

/** Session files decoded once per file stamp. A launch asks for the current session three times -- its theme, whether
  * it can be read at all, and the restore -- and the first full decode is the slowest step of a returning user's start
  * (#2422). A caller that arrives while a decode is under way joins it.
  *
  * Failures are kept like results, so each caller handles the same error exactly as it would have handled its own.
  */
final class SessionDecodes private (
    clock: IO[FiniteDuration],
    attributes: FileStamp.Attributes,
    read: Path => IO[String],
    latest: Ref[IO, Option[SessionDecodes.Entry]]
):

  def decoded(path: Path): IO[SessionState] =
    FileStamp.observe(path, clock, attributes).flatMap {
      case Some(observed) if observed.vouches => shared(path, observed.stamp)
      case _                                  => decode(path)
    }

  /** Starts decoding the current session of `sessionRoot` ahead of the first caller. Anything unusual -- an interrupted
    * write to replay, an index that cannot be read -- is left to that caller, which repairs and reports it, so a
    * prefetch never writes, moves or reports anything itself.
    */
  def prefetchCurrent(sessionRoot: Path): IO[Unit] =
    currentSessionFile(sessionRoot)
      .flatMap(_.traverse_(decoded(_).void))
      .handleError(_ => ())

  private def shared(path: Path, stamp: FileStamp): IO[SessionState] =
    Deferred[IO, Either[Throwable, SessionState]].flatMap { fresh =>
      latest
        .modify {
          case current @ Some(entry) if entry.path == path && entry.stamp == stamp => (current, entry.result.get)
          // Uncancelable so that a cancelled first caller, such as a prefetch cut short, still leaves a result: a
          // decode left unfinished must never reach a later caller as a failure, which would set the session aside.
          case _ =>
            (Some(SessionDecodes.Entry(path, stamp, fresh)), decode(path).attempt.flatTap(fresh.complete).uncancelable)
        }
        .flatten
        .rethrow
    }

  private def decode(path: Path): IO[SessionState] =
    read(path).flatMap(json => IO.fromEither(_root_.io.circe.parser.decode[SessionState](json)))

  private def currentSessionFile(sessionRoot: Path): IO[Option[Path]] =
    val indexFile = sessionRoot.resolve(SessionPaths.IndexFileName)
    IO.blocking(Files.exists(sessionRoot.resolve(SessionPaths.PendingFileName)) || !Files.isRegularFile(indexFile))
      .flatMap {
        case true => IO.none
        case false =>
          IO.blocking(Files.readString(indexFile))
            .flatMap(json => IO.fromEither(_root_.io.circe.parser.decode[SessionIndex](json)))
            .flatMap { index =>
              val sessionsRoot = sessionRoot.resolve(SessionPaths.SessionsDirectoryName).toAbsolutePath.normalize
              IO.blocking(
                index.currentSessionId
                  .flatMap(id => index.sessions.find(_.id == id))
                  .flatMap(metadata => SessionPaths.safeSessionPath(sessionsRoot, metadata.sessionFileName))
                  .filter(Files.isRegularFile(_))
              )
            }
      }

object SessionDecodes:

  final private case class Entry(path: Path, stamp: FileStamp, result: Deferred[IO, Either[Throwable, SessionState]])

  private val readUtf8: Path => IO[String] =
    path => IO.blocking(new String(Files.readAllBytes(path), StandardCharsets.UTF_8))

  def apply(
    clock: IO[FiniteDuration] = IO.realTime,
    attributes: FileStamp.Attributes = FileStamp.filesystem,
    read: Path => IO[String] = readUtf8
  ): SessionDecodes =
    new SessionDecodes(clock, attributes, read, Ref.unsafe(None))
