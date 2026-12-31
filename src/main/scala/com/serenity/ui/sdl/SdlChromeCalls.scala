package com.serenity.ui.sdl

import java.lang.foreign.MemorySegment

/** What a window that draws its own title bar asks of SDL: no border from the window manager, a hit-test that tells the
  * window manager where the window moves and resizes from, and the window manager's own menu.
  */
final private[sdl] class SdlChromeCalls(calls: SdlCalls):
  import calls.{checked, handle, scratch}
  import SdlFunction.*

  /** A driver that cannot change it says nothing and keeps the border as it was; [[windowFlags]] tells. */
  def setWindowBordered(window: SdlWindow, bordered: Boolean): Either[SdlError, Unit] =
    checked(SetWindowBordered)(handle(SetWindowBordered).invokeExact(window.handle, bordered): Boolean)

  /** The window's `SDL_WINDOW_*` flags. */
  def windowFlags(window: SdlWindow): Long = handle(GetWindowFlags).invokeExact(window.handle): Long

  /** `callback` is an `SDL_HitTest`, called on the thread that pumps events; a driver without hit-testing refuses it.
    */
  def setWindowHitTest(window: SdlWindow, callback: MemorySegment): Either[SdlError, Unit] =
    checked(SetWindowHitTest)(
      handle(SetWindowHitTest).invokeExact(window.handle, callback, MemorySegment.NULL): Boolean
    )

  def clearWindowHitTest(window: SdlWindow): Either[SdlError, Unit] =
    setWindowHitTest(window, MemorySegment.NULL)

  /** At `x`, `y` in the window's [[WindowUnits]]. */
  def showWindowSystemMenu(window: SdlWindow, x: Int, y: Int): Either[SdlError, Unit] =
    checked(ShowWindowSystemMenu)(handle(ShowWindowSystemMenu).invokeExact(window.handle, x, y): Boolean)

  /** The Wayland objects behind `window`, when SDL drives it on Wayland and gives all three. */
  def waylandWindow(window: SdlWindow): Option[SdlChromeCalls.WaylandWindow] =
    val globals    = handle(GetGlobalProperties).invokeExact(): Int
    val properties = handle(GetWindowProperties).invokeExact(window.handle): Int
    val display    = pointerProperty(globals, SdlChromeCalls.DisplayProperty)
    val surface    = pointerProperty(properties, SdlChromeCalls.SurfaceProperty)
    val toplevel   = pointerProperty(properties, SdlChromeCalls.ToplevelProperty)
    Option.when(display != 0L && surface != 0L && toplevel != 0L)(
      SdlChromeCalls.WaylandWindow(display, surface, toplevel)
    )

  private def pointerProperty(properties: Int, name: String): Long =
    if properties == 0 then 0L
    else
      scratch(area =>
        (handle(GetPointerProperty).invokeExact(properties, area.allocateFrom(name), MemorySegment.NULL): MemorySegment)
          .address()
      )

private[sdl] object SdlChromeCalls:

  /** The addresses of a window's `wl_display`, `wl_surface` and `xdg_toplevel`, which SDL owns. */
  final case class WaylandWindow(display: Long, surface: Long, toplevel: Long)

  val DisplayProperty  = "SDL.video.wayland.wl_display"
  val SurfaceProperty  = "SDL.window.wayland.surface"
  val ToplevelProperty = "SDL.window.wayland.xdg_toplevel"
