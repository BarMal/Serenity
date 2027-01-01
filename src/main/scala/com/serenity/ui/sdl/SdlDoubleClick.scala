package com.serenity.ui.sdl

/** How close two presses must be, in time and in the window's units, to make a double click, as SDL counts clicks: its
  * own hints, or its defaults where they are not set. SDL counts them itself for the presses it passes on; a press it
  * keeps to move the window it only says it moved it for, so the window counts those.
  */
final case class SdlDoubleClick(timeMillis: Int, radius: Int):

  /** Whether a press `nanosAfter` the one before, and `dx`, `dy` from it, makes a double click with it. */
  def pairs(nanosAfter: Long, dx: Float, dy: Float): Boolean =
    nanosAfter >= 0L && nanosAfter < timeMillis * 1000000L && math.abs(dx) <= radius && math.abs(dy) <= radius

object SdlDoubleClick:

  val TimeHint   = "SDL_MOUSE_DOUBLE_CLICK_TIME"
  val RadiusHint = "SDL_MOUSE_DOUBLE_CLICK_RADIUS"

  /** SDL's own, where its hints are not set: src/events/SDL_mouse.c. */
  val SdlDefault: SdlDoubleClick = SdlDoubleClick(timeMillis = 500, radius = 32)

  def from(hint: String => Option[String]): SdlDoubleClick =
    def read(name: String, otherwise: Int): Int = hint(name).flatMap(_.trim.toIntOption).getOrElse(otherwise)
    SdlDoubleClick(read(TimeHint, SdlDefault.timeMillis), read(RadiusHint, SdlDefault.radius))
