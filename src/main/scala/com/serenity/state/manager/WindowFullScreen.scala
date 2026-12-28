package com.serenity.state.manager

import cats.effect.IO
import com.serenity.state.models.FullScreenRequest

/** The window's full screen as the state manager reaches it (#1999): a request the window resolves itself, and whether
  * it is in full screen now. A terminal has no window to fill, so it has neither.
  */
final case class WindowFullScreen(request: FullScreenRequest => IO[Unit], current: IO[Boolean])

object WindowFullScreen:
  val none: WindowFullScreen = WindowFullScreen(_ => IO.unit, IO.pure(false))

  /** Over a window's own calls, which return at once: the window does the work on its event thread. */
  def of(request: FullScreenRequest => Unit, current: => Boolean): WindowFullScreen =
    WindowFullScreen(fullScreen => IO(request(fullScreen)), IO(current))
