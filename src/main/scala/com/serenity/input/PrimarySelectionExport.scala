package com.serenity.input

import scala.concurrent.duration.*

import cats.effect.{IO, Resource}
import fs2.concurrent.SignallingRef
import org.typelevel.log4cats.Logger

/** Writes the primary selection once a selection settles (#3143): a drag or a run of Shift+arrows changes it at every
  * step, and on X11 and Wayland each write starts a clipboard tool. The writes run on a fiber of their own and touch
  * neither the state nor the frame loop.
  */
final class PrimarySelectionExport private (offered: SignallingRef[IO, Option[String]]):

  /** The selection now; it is written once nothing newer has been offered for the settle time. */
  def offer(text: String): IO[Unit] = offered.set(Some(text))

object PrimarySelectionExport:

  val Settle: FiniteDuration = 150.millis

  /** A failed write is logged, not shown: a tool that fails would otherwise raise a notice at every selection. */
  def resource(write: String => IO[Either[ClipboardFailure, Unit]], settle: FiniteDuration = Settle)(using
    Logger[IO]
  ): Resource[IO, PrimarySelectionExport] =
    for
      offered <- Resource.eval(SignallingRef[IO, Option[String]](None))
      _ <- offered.discrete.unNone
        .debounce(settle)
        .evalScan(Option.empty[String]) { (lastWritten, text) =>
          if lastWritten.contains(text) then IO.pure(lastWritten)
          else
            write(text).flatMap {
              case Right(())     => IO.pure(Some(text))
              case Left(failure) => Logger[IO].warn(s"[CLIPBOARD] primary selection not written: $failure").as(None)
            }
        }
        .compile
        .drain
        .background
    yield new PrimarySelectionExport(offered)
