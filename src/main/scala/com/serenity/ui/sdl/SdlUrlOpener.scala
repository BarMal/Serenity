package com.serenity.ui.sdl

import java.net.URI

import cats.effect.IO

/** Opens a URL through SDL for the SDL host, where `java.awt.Desktop` would start AWT. It hands the URL to the
  * desktop's browser and connects nowhere itself; the privacy statement's spec lists it for that hand-off.
  */
object SdlUrlOpener:

  def apply(window: SdlGlWindow): URI => IO[Unit] =
    of(url => window.onSdlThread(_.openUrl(url)))

  /** A URL SDL cannot open fails as `java.awt.Desktop` did, with SDL's reason, so the caller's notice still carries the
    * URL.
    */
  private[sdl] def of(open: String => IO[Either[SdlError, Unit]]): URI => IO[Unit] =
    uri =>
      open(uri.toString).flatMap {
        case Right(())   => IO.unit
        case Left(error) => IO.raiseError(new UnsupportedOperationException(error.describe))
      }
