package com.serenity.app

import java.nio.file.Path

import cats.data.EitherT
import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.serenity.diagnostics.FrameTimings
import com.serenity.state.models.AppState
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.SurfaceView
import com.serenity.ui.sdl.{
  ChromeRegions,
  Sdl,
  SdlError,
  SdlGlWindow,
  SdlIcon,
  SdlWindowControl,
  SdlWindowHost,
  TitleBarChromeRegions
}
import com.serenity.ui.skia.{RgbaImage, SkiaGlPresenter}

object SdlGuiWindow:

  /** Opens an SDL window drawn with GL, or says why it could not be, with nothing left open. `report` is told what the
    * window could not do afterwards: a frame that was not drawn, or a request SDL refused. `desktopOpens` takes the
    * files the desktop asks the application to open.
    */
  def open(
    sdl: Sdl,
    settings: SdlGlWindow.Settings,
    metrics: CellMetrics,
    report: String => Unit,
    timings: FrameTimings,
    desktopOpens: List[Path] => Unit
  ): Resource[IO, Either[SdlError, GuiWindow]] =
    val opened =
      for
        window    <- EitherT(SdlGlWindow.open(sdl, settings))
        control   <- EitherT(Resource.eval(SdlWindowControl.of(window, metrics, error => report(error.describe))))
        _         <- EitherT.liftF(Resource.eval(IO(control.installDesktopOpens(desktopOpens))))
        _         <- EitherT.liftF(SdlWindowControl.movingItself(window, control, report))
        _         <- EitherT.liftF(showIcon(window, control, report).background)
        presenter <- EitherT(SkiaGlPresenter.open(window, timings = timings))
        host      <- EitherT.liftF(Resource.eval(SdlWindowHost(window, control)))
      yield GuiWindow(
        host,
        SdlFramePainter(
          presenter,
          () => control.surface,
          report,
          timings,
          control.textInputAt,
          control.caretPainted,
          chromeOf(window, control)
        )
      )
    opened.value

  // A window with a border leaves its chrome to the window manager, so it has none to publish.
  private def chromeOf(window: SdlGlWindow, control: SdlWindowControl): (AppState, SurfaceView) => Unit =
    if !window.borderless then (_, _) => ()
    else
      (state, view) =>
        control.publishChrome(
          TitleBarChromeRegions.of(
            state,
            view.metrics,
            view.viewportSize,
            view.geometry.logicalWidthPx,
            view.geometry.logicalHeightPx,
            control.windowUnits,
            control.isFullScreen,
            if control.movesItself then ChromeRegions.MoveBy.Application else ChromeRegions.MoveBy.Sdl
          )
        )

  // Decoded beside start-up rather than on the way to the first frame. A compositor without the icon protocol refuses
  // the icon, which the first-paint line says; its panel shows the desktop file's icon instead.
  private def showIcon(window: SdlGlWindow, control: SdlWindowControl, report: String => Unit): IO[Unit] =
    window
      .onSdlThread(_.currentVideoDriver)
      .flatMap(driver =>
        IO.blocking(RgbaImage.applicationIcon)
          .flatMap {
            case Right(image) => IO(control.setIcon(SdlIcon(image.width, image.height, image.rgba)))
            case Left(reason) => IO(report(s"No window icon: $reason"))
          }
          .whenA(SdlIcon.shownOn(driver))
      )
