package com.serenity.input

import cats.effect.{IO, Resource}
import org.typelevel.log4cats.Logger

/** A window's two clipboards: the one copy and paste use, and the Linux primary selection (#3143). */
final case class WindowClipboards(system: SystemClipboard[IO], primarySelection: PrimarySelectionLink)

object WindowClipboards:

  /** `windowClipboard` and `windowPrimary` are the window system's own clipboard and primary selection, where it has
    * them.
    */
  def resource(
    windowClipboard: Option[SystemClipboard[IO]],
    windowPrimary: Option[SystemClipboard[IO]]
  )(using Logger[IO]): Resource[IO, WindowClipboards] =
    for
      system           <- Resource.eval(SystemClipboards.forWindow(windowClipboard))
      primarySelection <- PrimarySelectionLink.forWindow(windowClipboard, windowPrimary)
    yield WindowClipboards(system, primarySelection)
