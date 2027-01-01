package com.serenity.ui.sdl

import java.lang.foreign.MemorySegment

/** What a window that draws its own title bar asks of SDL: no border from the window manager, a hit-test that tells the
  * window manager where the window moves and resizes from, and the window manager's own menu.
  */
final private[sdl] class SdlChromeCalls(calls: SdlCalls):
  import calls.{checked, handle}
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
