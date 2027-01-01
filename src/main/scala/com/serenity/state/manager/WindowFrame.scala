package com.serenity.state.manager

import cats.effect.IO

/** What the window does that only the window system can: minimise it, and maximise or restore it as it is now. The
  * default is the terminal's, which has no window to do either to.
  */
final case class WindowFrame(minimize: IO[Unit], toggleMaximize: IO[Unit])

object WindowFrame:
  val none: WindowFrame = WindowFrame(IO.unit, IO.unit)

  /** The window's own controls, called on the thread that runs the effect; each only queues work for the window. */
  def of(minimize: () => Unit, toggleMaximize: () => Unit): WindowFrame =
    WindowFrame(IO(minimize()), IO(toggleMaximize()))
