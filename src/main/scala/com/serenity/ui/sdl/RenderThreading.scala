package com.serenity.ui.sdl

/** Whether a window's frames are drawn and swapped on a thread of their own or on the window's thread (#2380). */
enum RenderThreading:
  /** A render thread, so the window's thread goes on taking events while a frame is drawn. */
  case Separate

  /** The window's thread: events wait for a frame being drawn. */
  case Shared

object RenderThreading:

  val Property = "serenity.sdl.renderThread"

  /** [[Shared]] unless `-Dserenity.sdl.renderThread=separate`. On four cores saturated by Mesa's software renderer, the
    * render thread took a burst's last key about 4 ms sooner at the median but up to 12 ms later at the 95th
    * percentile, and won outright once two cores were left free: it is the default once a laptop with a GPU shows it
    * winning (bench/README.md).
    */
  def of(properties: Map[String, String]): RenderThreading =
    if properties.get(Property).contains("separate") then Separate else Shared
