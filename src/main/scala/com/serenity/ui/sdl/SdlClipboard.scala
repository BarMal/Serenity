package com.serenity.ui.sdl

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.input.{ClipboardFailure, SystemClipboard}

/** The system clipboard through SDL, for the SDL host: Win32's on Windows and the window's own selection on X11 and
  * Wayland, with no AWT. SDL wants its clipboard used from its own thread, so every call goes there.
  */
object SdlClipboard:

  def apply(window: SdlGlWindow): SystemClipboard[IO] =
    of(window.onSdlThread(_.clipboardText), text => window.onSdlThread(_.setClipboardText(text)))

  /** The desktop's primary selection through SDL (#3143), where [[hasPrimarySelection]]. */
  def primary(window: SdlGlWindow): SystemClipboard[IO] =
    of(window.onSdlThread(_.primarySelectionText), text => window.onSdlThread(_.setPrimarySelectionText(text)))

  /** SDL reaches the desktop's primary selection on X11 and Wayland only. Under any other video driver it keeps a copy
    * that only Serenity can read, which would be a second clipboard no other application shares.
    */
  def hasPrimarySelection(videoDriver: Option[String]): Boolean =
    videoDriver.exists(PrimarySelectionDrivers.contains)

  private val PrimarySelectionDrivers = Set("x11", "wayland")

  /** What SDL refuses, or an error a call throws, becomes [[ClipboardFailure.SystemUnavailable]] with the reason, so
    * the copy stays inside Serenity and the notice says why.
    */
  private[sdl] def of(
    read: IO[Either[SdlError, Option[String]]],
    write: String => IO[Either[SdlError, Unit]]
  ): SystemClipboard[IO] =
    SystemClipboard(unavailableOnError(read), text => unavailableOnError(write(text)))

  private def unavailableOnError[A](call: IO[Either[SdlError, A]]): IO[Either[ClipboardFailure, A]] =
    call.attempt.map {
      case Right(result) => result.leftMap(error => ClipboardFailure.SystemUnavailable(error.describe))
      case Left(thrown) =>
        Left(
          ClipboardFailure.SystemUnavailable(Option(thrown.getMessage).filter(_.nonEmpty).getOrElse(thrown.toString))
        )
    }
