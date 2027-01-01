package com.serenity.app

import java.nio.file.Path

import cats.effect.std.Dispatcher
import cats.effect.{IO, Resource}
import com.serenity.config.{AppConfig, PreferredWindowSize}
import com.serenity.diagnostics.FrameTimings
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.FrameSurfaceFactory
import com.serenity.ui.sdl.{RenderThreading, Sdl, SdlError, SdlGlWindow}
import com.serenity.ui.terminal.{SwingWindowHost, WindowIconsAhead}

object GuiWindowSelection:

  /** What a window is opened with, whichever window system it is. `report` is told what it could not do later on;
    * `desktopOpens` takes the files the desktop asks to open through the window, which only SDL's window reports.
    * `surfaces` is the Swing window's alone, and only it builds them: the SDL window draws on its own GL surface, and
    * building the Skia layer factory would load Swing. `named` (as in `WindowClass.takeFrom`) is the Swing window's
    * too: the SDL one names itself.
    */
  final case class Opening(
      codeMetrics: CellMetrics,
      uiMetrics: CellMetrics,
      config: AppConfig,
      frameTimings: FrameTimings,
      title: String,
      report: String => IO[Unit],
      desktopOpens: List[Path] => Unit,
      surfaces: () => FrameSurfaceFactory,
      named: Runnable => Thread = new Thread(_)
  )

  final class SdlWindowUnavailable(error: SdlError)
      extends RuntimeException(s"the SDL3 window could not be opened: ${error.describe}")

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

  /** Opens the chosen window. A chosen SDL window that cannot be opened fails the launch: a silent Swing window would
    * have whoever asked for SDL judging the wrong one. The library is the process's one ([[SdlLibraryAhead]]).
    */
  def open(
    choice: WindowHostChoice,
    opening: Opening,
    loadSdl: () => Either[SdlError, Sdl] = () => SdlLibraryAhead.loaded
  ): Resource[IO, GuiWindow] =
    choice match
      case WindowHostChoice.Swing => swing(opening)
      case WindowHostChoice.Sdl3 =>
        Resource
          .eval(IO.blocking(loadSdl()))
          .flatMap(_.fold(error => Resource.pure(Left(error)), sdl(_, opening)))
          .evalMap(_.fold(error => IO.raiseError(SdlWindowUnavailable(error)), IO.pure))

  private def swing(opening: Opening): Resource[IO, GuiWindow] =
    Resource
      .eval(IO(opening.surfaces()))
      .flatMap(surfaces =>
        SwingWindowHost
          .resource(
            opening.codeMetrics,
            opening.uiMetrics,
            opening.config.windowChromeMode,
            opening.config.preferredWindowSize,
            opening.frameTimings,
            opening.title,
            surfaces.prepare,
            opening.named
          )
          .map(host => GuiWindow(host, TargetFramePainter(host.target, surfaces)))
      )

  private def sdl(library: Sdl, opening: Opening): Resource[IO, Either[SdlError, GuiWindow]] =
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
            RenderThreading.choice(sys.props.toMap)
          ),
          opening.codeMetrics,
          reason => dispatcher.unsafeRunAndForget(opening.report(reason)),
          opening.frameTimings,
          opening.desktopOpens
        )
      )
