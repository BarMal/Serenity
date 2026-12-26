package com.serenity.app

import java.nio.file.Path

import cats.data.EitherT
import cats.effect.{IO, Resource}
import com.serenity.diagnostics.FrameTimings
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.sdl.{Sdl, SdlError, SdlGlWindow, SdlWindowControl, SdlWindowHost}
import com.serenity.ui.skia.SkiaGlPresenter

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
        presenter <- EitherT(SkiaGlPresenter.open(window, timings = timings))
        host      <- EitherT.liftF(Resource.eval(SdlWindowHost(window, control)))
      yield GuiWindow(
        host,
        SdlFramePainter(presenter, () => control.surface, report, timings, control.textInputAt, control.caretPainted)
      )
    opened.value
