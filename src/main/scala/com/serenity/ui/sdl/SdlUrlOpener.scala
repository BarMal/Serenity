package com.serenity.ui.sdl

import cats.effect.IO
import com.serenity.io.ExternalBrowser

/** Opens a URL through SDL for the SDL host, where `java.awt.Desktop` would start AWT. */
object SdlUrlOpener:

  def apply(window: SdlGlWindow): ExternalBrowser.Opener =
    of(url => window.onSdlThread(_.openUrl(url)))

  /** A URL SDL cannot open fails as `java.awt.Desktop` did, with SDL's reason, so the caller's notice still carries the
    * URL.
    */
  private[sdl] def of(open: String => IO[Either[SdlError, Unit]]): ExternalBrowser.Opener =
    uri =>
      open(uri.toString).flatMap {
        case Right(())   => IO.unit
        case Left(error) => IO.raiseError(new UnsupportedOperationException(error.describe))
      }
