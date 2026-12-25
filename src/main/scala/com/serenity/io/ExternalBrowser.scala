package com.serenity.io

import java.awt.Desktop
import java.net.URI

import cats.effect.IO
import com.serenity.diagnostics.Platform
import com.serenity.process.{OutputHandling, ProcessOwner, ProcessService, ProcessSpec}

object ExternalBrowser:

  /** Opens a URL in the desktop's browser, failing where there is none. */
  type Opener = URI => IO[Unit]

  /** Fails with `UnsupportedOperationException` when the platform has no browser to open, such as a headless session.
    */
  def browse(uri: URI): IO[Unit] =
    IO.blocking(Desktop.isDesktopSupported && Desktop.getDesktop.isSupported(Desktop.Action.BROWSE)).flatMap {
      case true  => IO.blocking(Desktop.getDesktop.browse(uri))
      case false => IO.raiseError(new UnsupportedOperationException("No desktop browser is available"))
    }

  /** The OS's own opener for `uri`, with the URL as one argument. Windows has none: `cmd /c start` would split a URL at
    * its first `&`.
    */
  def command(platform: Platform, uri: URI): Option[List[String]] =
    platform match
      case Platform.Other   => Some(List("xdg-open", uri.toString))
      case Platform.MacOs   => Some(List("open", uri.toString))
      case Platform.Windows => None

  /** Starts the opener without waiting: `xdg-open` with no desktop runs `$BROWSER` itself, until the browser closes.
    * Fails when the opener cannot be started, so the caller can show the URL instead.
    */
  def open(service: ProcessService, platform: Platform, environment: Map[String, String] = Map.empty)(
    uri: URI
  ): IO[Unit] =
    command(platform, uri) match
      case Some(opener) =>
        service.launchDetached(
          ProcessSpec(opener, ProcessOwner("browser"), environment = environment, output = OutputHandling.Discard)
        )
      case None => IO.raiseError(new UnsupportedOperationException(s"No detached opener on $platform"))
