package com.serenity.state.models

/** What the application asks of the window's borderless full screen (#1999). The window resolves it against its own
  * state, which only it knows for certain: the platform can leave full screen without asking.
  */
enum FullScreenRequest:
  case Toggle, Enter, Leave

  def wantsFullScreen(fullScreenNow: Boolean): Boolean =
    this match
      case Toggle => !fullScreenNow
      case Enter  => true
      case Leave  => false

object FullScreenRequest:

  /** A preset's choice: none leaves the window as it is. */
  def fromPreset(fullScreen: Option[Boolean]): Option[FullScreenRequest] =
    fullScreen.map(if _ then Enter else Leave)
