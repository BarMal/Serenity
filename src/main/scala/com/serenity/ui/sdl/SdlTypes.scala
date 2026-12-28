package com.serenity.ui.sdl

import java.lang.foreign.MemorySegment

/** An `SDL_Window *`. Valid until [[Sdl.destroyWindow]]. */
final case class SdlWindow private[sdl] (handle: MemorySegment)

/** An `SDL_GLContext`. Current on one thread at a time; valid until [[Sdl.glDestroyContext]]. */
final case class SdlGlContext private[sdl] (handle: MemorySegment)

/** An `SDL_Cursor *`. */
final case class SdlCursor private[sdl] (handle: MemorySegment)

final case class SdlRect(x: Int, y: Int, width: Int, height: Int)

/** A window icon: `rgba` holds red, green, blue and alpha bytes, row by row, with alpha not multiplied in. */
final case class SdlIcon(width: Int, height: Int, rgba: IArray[Byte])

object SdlIcon:
  private val Desktopless = Set("offscreen", "dummy")

  /** Whether the video driver has a desktop that shows window icons; the others refuse one as unsupported. */
  def shownOn(driver: Option[String]): Boolean = !driver.exists(Desktopless.contains)

/** The frame the window system draws around a window, in the window's coordinates. */
final case class WindowBorders(top: Int, left: Int, bottom: Int, right: Int)

object WindowBorders:
  val None: WindowBorders = WindowBorders(0, 0, 0, 0)

/** Where a window is on the screen: `inner` is its own area and `outer` takes in the frame around it. SDL gives them in
  * the window's coordinates, which on X11 are the screen's pixels; Wayland does not tell a window where it is.
  */
final case class WindowBounds(outer: SdlRect, inner: SdlRect)

object WindowBounds:

  def of(position: (Int, Int), size: (Int, Int), borders: WindowBorders): WindowBounds =
    val ((x, y), (width, height)) = (position, size)
    WindowBounds(
      outer = SdlRect(
        x - borders.left,
        y - borders.top,
        width + borders.left + borders.right,
        height + borders.top + borders.bottom
      ),
      inner = SdlRect(x, y, width, height)
    )

/** The pixels a window shows, as SDL lays them out: `pitch` bytes a row, `format` an `SDL_PixelFormat`. SDL replaces
  * the surface when the window's size changes, so ask for it again each frame.
  */
final case class SdlSurface(width: Int, height: Int, pitch: Int, format: Int, pixels: MemorySegment)

/** A display in the [[WindowUnits]] windows are sized in. `usable` leaves out what the desktop keeps for itself, such
  * as a panel; `contentScale` is the scale the desktop asks content to be drawn at.
  */
final case class SdlDisplay(bounds: SdlRect, usable: SdlRect, contentScale: Float, refreshRate: Option[Float])
