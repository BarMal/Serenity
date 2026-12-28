package com.serenity.io

import java.net.URI

import cats.effect.IO
import com.serenity.diagnostics.Platform
import com.serenity.process.{OutputHandling, ProcessLauncher, ProcessOwner, ProcessService, ProcessSpec}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** Opens a URL in the user's browser the OS's own way. Fails when the opener cannot be started, so the caller can show
  * the URL instead.
  */
object ExternalBrowser:

  /** Opens a URL in the desktop's browser, failing where there is none. */
  type Opener = URI => IO[Unit]

  /** How every window opens a URL: the OS's own opener, started detached. Not AWT's `Desktop`, which would start AWT
    * for a window that has none, and not SDL_OpenURL, which wants SDL's main thread (the one that delivers input) and
    * on Linux waits there for a Wayland activation token and the D-Bus portal, stalling the window. It hands the URL to
    * the desktop's browser and connects nowhere itself; the privacy statement's spec lists it for that hand-off.
    */
  val desktop: Opener =
    uri =>
      Slf4jLogger.create[IO].flatMap { logger =>
        given Logger[IO] = logger
        ProcessService.create(ProcessLauncher.system).flatMap(desktopOpener(_, Platform.current)(uri))
      }

  /** Logs before and after the hand-off, so a stalled one shows where it stopped. */
  private[io] def desktopOpener(service: ProcessService, platform: Platform)(using logger: Logger[IO]): Opener =
    uri =>
      logger.info(s"[URL] opening $uri") >>
        open(service, platform)(uri) >>
        logger.info(s"[URL] handed $uri to the desktop")

  /** The OS's own opener for `uri`, with the URL as one argument. Windows has none: `cmd /c start` would split a URL at
    * its first `&`, so it goes through [[WindowsShell]].
    */
  def command(platform: Platform, uri: URI): Option[List[String]] =
    platform match
      case Platform.Other   => Some(List("xdg-open", uri.toString))
      case Platform.MacOs   => Some(List("open", uri.toString))
      case Platform.Windows => None

  /** Starts the opener without waiting: `xdg-open` with no desktop runs `$BROWSER` itself, until the browser closes. */
  def open(service: ProcessService, platform: Platform, environment: Map[String, String] = Map.empty)(
    uri: URI
  ): IO[Unit] =
    command(platform, uri) match
      case Some(opener) =>
        service.launchDetached(
          ProcessSpec(opener, ProcessOwner("browser"), environment = environment, output = OutputHandling.Discard)
        )
      case None => WindowsShell.open(uri.toString)
