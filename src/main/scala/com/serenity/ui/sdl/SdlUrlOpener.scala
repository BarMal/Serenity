package com.serenity.ui.sdl

import java.net.URI

import cats.effect.IO
import com.serenity.diagnostics.Platform
import com.serenity.io.ExternalBrowser
import com.serenity.process.{ProcessLauncher, ProcessService}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** Opens a URL for the SDL host, where `java.awt.Desktop` would start AWT. It hands the URL to the desktop's browser
  * and connects nowhere itself; the privacy statement's spec lists it for that hand-off.
  */
object SdlUrlOpener:

  def apply(window: SdlGlWindow): URI => IO[Unit] =
    uri =>
      Slf4jLogger.create[IO].flatMap { logger =>
        given Logger[IO] = logger
        val detached: URI => IO[Unit] = target =>
          ProcessService.create(ProcessLauncher.system).flatMap(ExternalBrowser.open(_, Platform.current)(target))
        logger.info(s"[URL] opening $uri") >>
          forPlatform(Platform.current, detached, of(url => window.onSdlThread(_.openUrl(url))))(uri) >>
          logger.info(s"[URL] handed $uri to the desktop")
      }

  /** On Linux SDL_OpenURL asks the compositor for an activation token and then the D-Bus portal, on the thread that
    * delivers input, before it starts `xdg-open`; either can stall the window. So Linux starts `xdg-open` itself,
    * detached, and only Windows and macOS go through SDL.
    */
  private[sdl] def forPlatform(platform: Platform, detached: URI => IO[Unit], sdl: URI => IO[Unit]): URI => IO[Unit] =
    platform match
      case Platform.Other                    => detached
      case Platform.Windows | Platform.MacOs => sdl

  /** A URL SDL cannot open fails as `java.awt.Desktop` did, with SDL's reason, so the caller's notice still carries the
    * URL.
    */
  private[sdl] def of(open: String => IO[Either[SdlError, Unit]]): URI => IO[Unit] =
    uri =>
      open(uri.toString).flatMap {
        case Right(())   => IO.unit
        case Left(error) => IO.raiseError(new UnsupportedOperationException(error.describe))
      }
