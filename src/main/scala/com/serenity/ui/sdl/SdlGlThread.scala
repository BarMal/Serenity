package com.serenity.ui.sdl

import cats.effect.IO

/** The thread a window's GL context is current on once the window has handed it over (#2380): frames are drawn,
  * presented and swapped here, so the window's own thread goes on taking events while a frame is drawn. Tasks run in
  * the order they were posted, whichever thread posts them.
  */
final class SdlGlThread private[sdl] (sdl: Sdl, val window: SdlWindow, loop: SdlEventLoop):

  /** Queues `use` for this thread and returns at once. */
  def post(use: Sdl => Unit): Unit = loop.execute(() => use(sdl))

  /** Runs `use` on this thread. */
  def run[A](use: Sdl => A): IO[A] = IO(use(sdl)).evalOn(loop)

  /** What the thread is doing now, read without waiting for it. */
  def threadState: String = loop.describe
