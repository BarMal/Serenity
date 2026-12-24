package com.serenity.ui.terminal

import cats.effect.IO

object WindowIconsAhead:

  /** Starts `decode` -- the window icons, by default -- on a blocking thread and returns at once, so the decode runs
    * while start-up carries on and the frame, which sets the icons as it is built, finds them decoded (or waits on the
    * rest of a decode still running) instead of reading the file on the way to the first frame. A decode that fails is
    * read again by the frame, which reports it as it always has.
    */
  def decode(icons: => Any = SwingWindow.applicationIconImages): IO[Unit] =
    IO.blocking(icons).attempt.start.void
