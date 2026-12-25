package com.serenity.input

import cats.effect.Sync
import cats.syntax.all.*
import cats.{Applicative, Functor}

/** A cold capability (user-initiated, not a per-keystroke/per-frame boundary) expressed as a record of functions rather
  * than a trait -- see #1017. A test double is a record literal, not a subclass; wrapping one in logging or retry is
  * `copy(readText = ...)`. A failure is returned, never swallowed, so the caller can say what happened.
  */
final case class SystemClipboard[F[_]](
    readText: F[Either[ClipboardFailure, Option[String]]],
    writeText: String => F[Either[ClipboardFailure, Unit]]
)

object SystemClipboard:

  /** A clipboard that cannot fail, such as Serenity's own. */
  def infallible[F[_] : Functor](read: F[Option[String]], write: String => F[Unit]): SystemClipboard[F] =
    SystemClipboard(read.map(Right(_)), text => write(text).map(Right(_)))

  /** A clipboard that is never reachable, saying why each time it is used. */
  def unavailable[F[_] : Applicative](failure: ClipboardFailure): SystemClipboard[F] =
    SystemClipboard(Applicative[F].pure(Left(failure)), _ => Applicative[F].pure(Left(failure)))

  /** The OS clipboard reached through `read` and `write`, whose errors become [[ClipboardFailure.SystemUnavailable]].
    */
  def guarded[F[_] : Sync](read: F[Option[String]], write: String => F[Unit]): SystemClipboard[F] =
    SystemClipboard(
      read.attempt.map(_.leftMap(systemUnavailable)),
      text => write(text).attempt.map(_.leftMap(systemUnavailable))
    )

  private def systemUnavailable(error: Throwable): ClipboardFailure =
    ClipboardFailure.SystemUnavailable(
      Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
    )
