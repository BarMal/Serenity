package com.serenity.ui.sdl

import java.net.URI

import cats.effect.IO
import com.serenity.diagnostics.Platform
import com.serenity.io.ExternalBrowser
import com.serenity.process.{ProcessLauncher, ProcessService}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** Opens a URL for the SDL host the OS's own way, where `java.awt.Desktop` would start AWT. It hands the URL to the
  * desktop's browser and connects nowhere itself; the privacy statement's spec lists it for that hand-off.
  *
  * Not SDL_OpenURL: SDL wants it on its main thread, the one that delivers input, and on Linux it waits there for a
  * Wayland activation token and the D-Bus portal before it starts `xdg-open`, which stalls the window.
  */
object SdlUrlOpener:

  def apply(): URI => IO[Unit] =
    uri =>
      Slf4jLogger.create[IO].flatMap { logger =>
        given Logger[IO] = logger
        ProcessService.create(ProcessLauncher.system).flatMap(opener(_, Platform.current)(uri))
      }

  /** Logs before and after the hand-off, so a stalled one shows where it stopped. */
  private[sdl] def opener(service: ProcessService, platform: Platform)(using logger: Logger[IO]): URI => IO[Unit] =
    uri =>
      logger.info(s"[URL] opening $uri") >>
        ExternalBrowser.open(service, platform)(uri) >>
        logger.info(s"[URL] handed $uri to the desktop")
