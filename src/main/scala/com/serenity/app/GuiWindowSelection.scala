package com.serenity.app

import java.nio.file.Path

import cats.effect.std.Dispatcher
import cats.effect.{IO, Resource}
import com.serenity.config.{AppConfig, PreferredWindowSize}
import com.serenity.diagnostics.FrameTimings
import com.serenity.ui.host.WindowChromePolicy
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.FrameSurfaceFactory
import com.serenity.ui.sdl.{RenderThreading, Sdl, SdlError, SdlGlWindow}
import com.serenity.ui.terminal.{SwingWindowHost, WindowIconsAhead}

object GuiWindowSelection:

  /** What a window is opened with, whichever window system it is. `report` is told what it could not do later on;
    * `desktopOpens` takes the files the desktop asks to open through the window, which only SDL's window reports.
    * `surfaces` is the Swing window's alone, and only it builds them: the SDL window draws on its own GL surface, and
    * building the Skia layer factory would load Swing. `named` (as in `WindowClass.takeFrom`) is the Swing window's
    * too: the SDL one names itself. `frameTimings` gives the timings for a host, labelled as that host presents.
    */
  final case class Opening(
      codeMetrics: CellMetrics,
      uiMetrics: CellMetrics,
      config: AppConfig,
      frameTimings: WindowHostChoice => FrameTimings,
      title: String,
      report: String => IO[Unit],
      desktopOpens: List[Path] => Unit,
      surfaces: () => FrameSurfaceFactory,
      named: Runnable => Thread = new Thread(_)
  )

  final class SdlWindowUnavailable(error: SdlError)
      extends RuntimeException(s"the SDL3 window could not be opened: ${error.describe}")

  /** The window that opened, what the person should be told about how it came to be that one, and the timings of its
    * frames: those of the host that opened, so a Swing window SDL's gave way to is not timed as SDL's.
    */
  final case class Opened(window: GuiWindow, notice: Option[String], frameTimings: FrameTimings)

  def fellBackToSwing(error: SdlError): String =
    s"Serenity opened its Swing window because the SDL window could not open: ${error.describe}. " +
      "Start with --window-host=swing to skip trying SDL."

  /** Starts what the chosen window will want while start-up carries on: the Swing frame its `icons`, the SDL window its
    * `library`.
    */
  def prepare(
    choice: WindowHostChoice,
    windowed: Boolean,
    icons: IO[Unit] = WindowIconsAhead.decode(),
    library: IO[Unit] = SdlLibraryAhead.start()
  ): IO[Unit] =
    IO.whenA(windowed && choice == WindowHostChoice.Swing)(icons) >>
      IO.whenA(windowed && choice == WindowHostChoice.Sdl3)(library)

  /** Opens the chosen window. An SDL window that `--window-host` named and that cannot be opened fails the launch: a
    * silent Swing window would have whoever asked for SDL judging the wrong one. SDL's as the platform's default gives
    * way to Swing's, with a notice saying why. The library is the process's one ([[SdlLibraryAhead]]).
    */
  def open(
    request: WindowHostRequest,
    opening: Opening,
    loadSdl: () => Either[SdlError, Sdl] = () => SdlLibraryAhead.loaded
  ): Resource[IO, Opened] =
    request.choice match
      case WindowHostChoice.Swing => swingOpened(opening, None)
      case WindowHostChoice.Sdl3 =>
        val timings = opening.frameTimings(WindowHostChoice.Sdl3)
        Resource
          .eval(IO.blocking(loadSdl()))
          .flatMap(_.fold(error => Resource.pure(Left(error)), sdl(_, opening, timings)))
          .flatMap {
            case Right(window)                => Resource.pure(Opened(window, None, timings))
            case Left(error) if request.named => Resource.raiseError[IO, Opened, Throwable](SdlWindowUnavailable(error))
            case Left(error) =>
              val notice = fellBackToSwing(error)
              swingOpened(opening, Some(notice)).evalTap(_ => opening.report(notice))
          }

  private def swingOpened(opening: Opening, notice: Option[String]): Resource[IO, Opened] =
    val timings = opening.frameTimings(WindowHostChoice.Swing)
    swing(opening, timings).map(Opened(_, notice, timings))

  private def swing(opening: Opening, timings: FrameTimings): Resource[IO, GuiWindow] =
    Resource
      .eval(IO(opening.surfaces()))
      .flatMap(surfaces =>
        SwingWindowHost
          .resource(
            opening.codeMetrics,
            opening.uiMetrics,
            opening.config.windowChromeMode,
            opening.config.preferredWindowSize,
            timings,
            opening.title,
            surfaces.prepare,
            opening.named
          )
          .map(host => GuiWindow(host, TargetFramePainter(host.target, surfaces)))
      )

  private def sdl(library: Sdl, opening: Opening, timings: FrameTimings): Resource[IO, Either[SdlError, GuiWindow]] =
    val size = opening.config.preferredWindowSize.getOrElse(PreferredWindowSize.Default)
    Dispatcher
      .sequential[IO]
      .flatMap(dispatcher =>
        SdlGuiWindow.open(
          library,
          SdlGlWindow.Settings(
            opening.title,
            size.width,
            size.height,
            None,
            SdlSwapInterval.of(sys.props.toMap),
            RenderThreading.choice(sys.props.toMap),
            borderless = WindowChromePolicy.customOnSdl(
              opening.config.windowChromeMode,
              System.getProperty("os.name", ""),
              sys.env
            )
          ),
          opening.codeMetrics,
          reason => dispatcher.unsafeRunAndForget(opening.report(reason)),
          timings,
          opening.desktopOpens
        )
      )
