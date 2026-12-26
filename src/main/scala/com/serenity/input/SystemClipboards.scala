package com.serenity.input

import cats.effect.IO
import com.serenity.process.{ProcessLauncher, ProcessService}
import org.typelevel.log4cats.Logger

/** Builds the clipboard [[ClipboardStrategy.forHost]] picks for this machine. */
object SystemClipboards:

  /** `windowClipboard` is the window system's own clipboard, where it has one. */
  def forWindow(windowClipboard: Option[SystemClipboard[IO]])(using Logger[IO]): IO[SystemClipboard[IO]] =
    build(ClipboardHost.Window, terminalWriter = None, windowClipboard)

  /** `write` sends text to the terminal itself, which is where an OSC 52 copy goes. */
  def forTerminal(write: String => IO[Unit])(using Logger[IO]): IO[SystemClipboard[IO]] =
    build(ClipboardHost.Terminal, Some(write), windowClipboard = None)

  private def build(
    host: ClipboardHost,
    terminalWriter: Option[String => IO[Unit]],
    windowClipboard: Option[SystemClipboard[IO]]
  )(using Logger[IO]): IO[SystemClipboard[IO]] =
    for
      strategy <- IO.blocking(
        ClipboardStrategy.forHost(
          host,
          sys.props.getOrElse("os.name", ""),
          sys.env,
          ExternalClipboardTool.isExecutableOnPath,
          windowHasClipboard = windowClipboard.isDefined
        )
      )
      service   <- ProcessService.create(ProcessLauncher.system)
      clipboard <- of(strategy, terminalWriter, service, windowClipboard)
    yield clipboard

  /** With nothing to reach the system clipboard through, copies stay in Serenity's own clipboard, and say so. */
  private[input] def of(
    strategy: ClipboardStrategy,
    terminalWriter: Option[String => IO[Unit]],
    service: ProcessService,
    windowClipboard: Option[SystemClipboard[IO]] = None
  )(using Logger[IO]): IO[SystemClipboard[IO]] =
    strategy match
      case ClipboardStrategy.Awt                => IO.pure(AwtClipboard[IO])
      case ClipboardStrategy.ExternalTool(tool) => IO.pure(ExternalToolClipboard(tool, service))
      case ClipboardStrategy.Host =>
        IO.pure(windowClipboard.getOrElse(SystemClipboard.unavailable[IO](ClipboardFailure.NoTool)))
      case ClipboardStrategy.InProcess => IO.pure(SystemClipboard.unavailable[IO](ClipboardFailure.NoTool))
      case ClipboardStrategy.Osc52 =>
        terminalWriter match
          case Some(write) => InProcessClipboard[IO].map(inProcess => Osc52Clipboard[IO](write, inProcess))
          case None        => IO.pure(SystemClipboard.unavailable[IO](ClipboardFailure.NoTool))
