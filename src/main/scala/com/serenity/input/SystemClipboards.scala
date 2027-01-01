package com.serenity.input

import cats.effect.IO
import com.serenity.process.{ProcessLauncher, ProcessService}
import org.typelevel.log4cats.Logger

/** Builds the clipboard [[ClipboardStrategy.forHost]] picks for this machine. */
object SystemClipboards:

  /** `windowClipboard` is the window system's own clipboard, where it has one. */
  def forWindow(windowClipboard: Option[SystemClipboard[IO]])(using Logger[IO]): IO[SystemClipboard[IO]] =
    build(ClipboardHost.Window, terminalWriter = None, windowClipboard)

  /** The window's primary selection (#3143), or none where the desktop has none. It goes where the clipboard
    * [[forWindow]] picks goes, so `windowClipboard` is the same window-system clipboard given there, and
    * `windowPrimary` that window system's primary selection, where it has one.
    */
  def primaryForWindow(
    windowClipboard: Option[SystemClipboard[IO]],
    windowPrimary: Option[SystemClipboard[IO]]
  )(using Logger[IO]): IO[Option[SystemClipboard[IO]]] =
    for
      strategy <- strategyFor(ClipboardHost.Window, windowHasClipboard = windowClipboard.isDefined)
      service  <- ProcessService.create(ProcessLauncher.system)
      primary  <- primaryOf(strategy, service, windowPrimary)
    yield primary

  private[input] def primaryOf(
    clipboard: ClipboardStrategy,
    service: ProcessService,
    windowPrimary: Option[SystemClipboard[IO]]
  ): IO[Option[SystemClipboard[IO]]] =
    ClipboardStrategy.primaryFor(clipboard) match
      case Some(ClipboardStrategy.ExternalTool(tool)) => IO.pure(ExternalToolClipboard.primary(tool, service))
      case Some(ClipboardStrategy.InProcess)          => InProcessClipboard[IO].map(Some(_))
      case Some(ClipboardStrategy.Host)               => IO.pure(windowPrimary)
      case _                                          => IO.pure(None)

  private def strategyFor(host: ClipboardHost, windowHasClipboard: Boolean): IO[ClipboardStrategy] =
    IO.blocking(
      ClipboardStrategy.forHost(
        host,
        sys.props.getOrElse("os.name", ""),
        sys.env,
        ExternalClipboardTool.isExecutableOnPath,
        windowHasClipboard
      )
    )

  /** `write` sends text to the terminal itself, which is where an OSC 52 copy goes. */
  def forTerminal(write: String => IO[Unit])(using Logger[IO]): IO[SystemClipboard[IO]] =
    build(ClipboardHost.Terminal, Some(write), windowClipboard = None)

  private def build(
    host: ClipboardHost,
    terminalWriter: Option[String => IO[Unit]],
    windowClipboard: Option[SystemClipboard[IO]]
  )(using Logger[IO]): IO[SystemClipboard[IO]] =
    for
      strategy  <- strategyFor(host, windowHasClipboard = windowClipboard.isDefined)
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
      case ClipboardStrategy.Win32              => IO.pure(WindowsClipboard())
      case ClipboardStrategy.ExternalTool(tool) => IO.pure(ExternalToolClipboard(tool, service))
      case ClipboardStrategy.Host =>
        IO.pure(windowClipboard.getOrElse(SystemClipboard.unavailable[IO](ClipboardFailure.NoTool)))
      case ClipboardStrategy.InProcess => IO.pure(SystemClipboard.unavailable[IO](ClipboardFailure.NoTool))
      case ClipboardStrategy.Osc52 =>
        terminalWriter match
          case Some(write) => InProcessClipboard[IO].map(inProcess => Osc52Clipboard[IO](write, inProcess))
          case None        => IO.pure(SystemClipboard.unavailable[IO](ClipboardFailure.NoTool))
