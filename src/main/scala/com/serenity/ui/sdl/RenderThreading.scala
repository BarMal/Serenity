package com.serenity.ui.sdl

/** Whether a window's frames are drawn and swapped on a thread of their own or on the window's thread (#2380). */
enum RenderThreading:
  /** A render thread, so the window's thread goes on taking events while a frame is drawn. */
  case Separate

  /** The window's thread, as before the render thread: events wait for a frame being drawn. */
  case Shared

object RenderThreading:

  /** A thread of its own only where a context handed to a second thread has been seen to draw and swap: Linux. Caution,
    * here be imagine dragons: macOS wants windows on the main thread, and neither it nor Windows has been tried, so
    * they share the window's thread until a native run shows otherwise.
    */
  def forOs(osName: String): RenderThreading =
    if osName.toLowerCase(java.util.Locale.ROOT).startsWith("linux") then Separate else Shared

  def forThisOs: RenderThreading = forOs(sys.props.getOrElse("os.name", ""))
