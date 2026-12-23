package com.serenity.ui.display

import cats.effect.IO
import com.serenity.ui.display.DisplayScale.DeviceScale

/** A screen in the toolkit's logical pixels (device pixels divided by `scale`). The usable area leaves out what the
  * desktop keeps for itself, such as a panel or the dock.
  */
final case class Screen(
    width: Int,
    height: Int,
    usableWidth: Int,
    usableHeight: Int,
    scale: DeviceScale,
    refresh: RefreshRate
)

/** The screen a window opens on, as the window host reports it, for the callers that run before any window exists. */
trait ScreenInfo:
  /** The toolkit's default screen, which with several monitors need not be the one the desktop calls primary. `None`
    * when there is no screen, as on a headless run, or the host cannot say.
    */
  def defaultScreen: IO[Option[Screen]]

object ScreenInfo:
  val none: ScreenInfo = new ScreenInfo:
    def defaultScreen: IO[Option[Screen]] = IO.none
