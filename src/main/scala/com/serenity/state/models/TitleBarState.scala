package com.serenity.state.models

/** The title bar the application draws for a window that leaves it one (#2380): whether it is drawn, and whether the
  * window is maximised, for its Maximize or Restore control.
  */
final case class TitleBarState(drawn: Boolean = false, maximized: Boolean = false)
