package com.serenity.app

import cats.data.EitherT
import cats.effect.{IO, Resource}
import com.serenity.diagnostics.FrameTimings
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.sdl.{Sdl, SdlError, SdlGlWindow, SdlWindowControl, SdlWindowHost}
import com.serenity.ui.skia.SkiaGlPresenter

object SdlGuiWindow:

  /** Opens an SDL window drawn with GL, or says why it could not be, with nothing left open. `report` is told what the
    * window could not do afterwards: a frame that was not drawn, or a request SDL refused.
    */
  def open(
    sdl: Sdl,
    settings: SdlGlWindow.Settings,
    metrics: CellMetrics,
    report: String => Unit,
    timings: FrameTimings
  ): Resource[IO, Either[SdlError, GuiWindow]] =
    val opened =
      for
        window    <- EitherT(SdlGlWindow.open(sdl, settings))
        control   <- EitherT(Resource.eval(SdlWindowControl.of(window, metrics, error => report(error.describe))))
        presenter <- EitherT(SkiaGlPresenter.open(window, timings = timings))
      yield GuiWindow(
        SdlWindowHost(window, control),
        SdlFramePainter(presenter, () => control.surface, report, timings, control.textInputAt)
      )
    opened.value
