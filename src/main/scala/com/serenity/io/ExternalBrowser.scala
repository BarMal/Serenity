package com.serenity.io

import java.net.URI

import cats.effect.IO
import com.serenity.diagnostics.Platform
import com.serenity.process.{OutputHandling, ProcessLauncher, ProcessOwner, ProcessService, ProcessSpec}
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** Opens a URL in the user's browser the OS's own way. Fails when the opener cannot be started, so the caller can show
  * the URL instead.
  */
object ExternalBrowser:

  /** Opens a URL in the desktop's browser, failing where there is none. */
  type Opener = URI => IO[Unit]

  /** Windows has none: `cmd /c start` would split a URL at its first `&`, so it goes through [[WindowsShell]]. */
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

  def browse(uri: URI): IO[Unit] =
    for
      logger  <- Slf4jLogger.create[IO]
      service <- ProcessService.create(ProcessLauncher.system)(using logger)
      _       <- open(service, Platform.current)(uri)
    yield ()
