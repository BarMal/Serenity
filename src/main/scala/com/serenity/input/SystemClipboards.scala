package com.serenity.input

import cats.effect.IO
import com.serenity.process.{ProcessLauncher, ProcessService}
import org.typelevel.log4cats.Logger

/** Builds the clipboard [[ClipboardStrategy.forHost]] picks for this machine. */
object SystemClipboards:

  def forWindow(using Logger[IO]): IO[SystemClipboard[IO]] =
    build(ClipboardHost.Window, terminalWriter = None)

  /** The window's primary selection (#3143), or none where the desktop has none. */
  def primaryForWindow(using Logger[IO]): IO[Option[SystemClipboard[IO]]] =
    for
      strategy <- windowStrategy
      service  <- ProcessService.create(ProcessLauncher.system)
      primary <- ClipboardStrategy.primaryFor(strategy) match
        case Some(ClipboardStrategy.ExternalTool(tool)) => IO.pure(ExternalToolClipboard.primary(tool, service))
        case Some(ClipboardStrategy.InProcess)          => InProcessClipboard[IO].map(Some(_))
        case _                                          => IO.pure(None)
    yield primary

  private def windowStrategy: IO[ClipboardStrategy] =
    IO.blocking(
      ClipboardStrategy.forHost(
        ClipboardHost.Window,
        sys.props.getOrElse("os.name", ""),
        sys.env,
        ExternalClipboardTool.isExecutableOnPath
      )
    )

  /** `write` sends text to the terminal itself, which is where an OSC 52 copy goes. */
  def forTerminal(write: String => IO[Unit])(using Logger[IO]): IO[SystemClipboard[IO]] =
    build(ClipboardHost.Terminal, Some(write))

  private def build(host: ClipboardHost, terminalWriter: Option[String => IO[Unit]])(using
    Logger[IO]
  ): IO[SystemClipboard[IO]] =
    for
      strategy <- IO.blocking(
        ClipboardStrategy.forHost(
          host,
          sys.props.getOrElse("os.name", ""),
          sys.env,
          ExternalClipboardTool.isExecutableOnPath
        )
      )
      service   <- ProcessService.create(ProcessLauncher.system)
      clipboard <- of(strategy, terminalWriter, service)
    yield clipboard

  /** With nothing to reach the system clipboard through, copies stay in Serenity's own clipboard, and say so. */
  private[input] def of(
    strategy: ClipboardStrategy,
    terminalWriter: Option[String => IO[Unit]],
    service: ProcessService
  )(using Logger[IO]): IO[SystemClipboard[IO]] =
    strategy match
      case ClipboardStrategy.Awt                => IO.pure(SystemClipboard.awt[IO])
      case ClipboardStrategy.Win32              => IO.pure(WindowsClipboard())
      case ClipboardStrategy.ExternalTool(tool) => IO.pure(ExternalToolClipboard(tool, service))
      case ClipboardStrategy.InProcess          => IO.pure(SystemClipboard.unavailable[IO](ClipboardFailure.NoTool))
      case ClipboardStrategy.Osc52 =>
        terminalWriter match
          case Some(write) => InProcessClipboard[IO].map(inProcess => Osc52Clipboard[IO](write, inProcess))
          case None        => IO.pure(SystemClipboard.unavailable[IO](ClipboardFailure.NoTool))
