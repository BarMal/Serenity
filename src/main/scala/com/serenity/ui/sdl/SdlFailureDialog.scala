package com.serenity.ui.sdl

import java.nio.file.Path

import cats.effect.IO
import com.serenity.app.StartupFailure
import com.serenity.diagnostics.LogFolder

/** The dialog for a failure before the SDL window exists: SDL's own error box, so an SDL launch never starts AWT to say
  * it failed. It has no "Copy Report": SDL's clipboard needs a focused window, which a failed launch has not got, and
  * the message names the crash file. Without libSDL3, or where SDL can show no box, the console message is all there
  * is.
  */
object SdlFailureDialog:

  private val OpenLogs = "Open Logs Folder"
  private val Close    = "Close"
  private val Buttons  = List(OpenLogs, Close)

  /** What shows a box: title, message, buttons and the one Return and Escape choose; the index chosen, if any. */
  type Ask = (String, String, List[String], Int) => IO[Either[SdlError, Option[Int]]]

  def show(load: () => Either[SdlError, Sdl])(notice: StartupFailure.Notice): IO[Unit] =
    IO.blocking(load())
      .flatMap(
        _.fold(
          _ => IO.unit,
          sdl =>
            askUntilClosed(
              (title, message, buttons, default) => IO.blocking(sdl.showErrorBox(title, message, buttons, default)),
              LogFolder.open
            )(notice)
        )
      )

  private[sdl] def askUntilClosed(ask: Ask, openLogs: Path => IO[Unit])(notice: StartupFailure.Notice): IO[Unit] =
    ask(notice.title, notice.message, Buttons, Buttons.indexOf(Close)).flatMap {
      case Right(Some(chosen)) if Buttons.lift(chosen).contains(OpenLogs) =>
        openLogs(notice.logDirectory).handleError(_ => ()) >> askUntilClosed(ask, openLogs)(notice)
      case _ => IO.unit
    }
