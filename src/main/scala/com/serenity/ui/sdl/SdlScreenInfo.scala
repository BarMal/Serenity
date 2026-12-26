package com.serenity.ui.sdl

import cats.effect.IO
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.display.{RefreshRate, Screen, ScreenInfo}

/** The screen as SDL's primary display reports it, for the tools that size windows before opening any on the SDL host,
  * where asking AWT would start its toolkit beside SDL.
  */
final class SdlScreenInfo(sdl: Sdl, videoDriver: Option[String] = None) extends ScreenInfo:

  // SDL wants init, the query and quit on one thread, so they share one blocking call.
  def defaultScreen: IO[Option[Screen]] =
    IO.blocking {
      sdl.init(videoDriver).toOption.flatMap { _ =>
        try
          sdl.primaryDisplay.map(display =>
            SdlScreenInfo.screenOf(display, WindowUnits.of(sdl.currentVideoDriver, display.contentScale.toDouble))
          )
        finally sdl.quit()
      }
    }

object SdlScreenInfo:

  def screenOf(display: SdlDisplay, units: WindowUnits = WindowUnits.Logical): Screen =
    val scale = display.contentScale.toDouble.max(1.0)
    Screen(
      width = units.toLogical(display.bounds.width),
      height = units.toLogical(display.bounds.height),
      usableWidth = units.toLogical(display.usable.width),
      usableHeight = units.toLogical(display.usable.height),
      scale = DeviceScale(scale, scale),
      refresh = RefreshRate.of(display.refreshRate.fold(0)(math.round))
    )
