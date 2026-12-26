package com.serenity.input

import cats.effect.{IO, Resource}
import org.typelevel.log4cats.Logger

/** A window's two clipboards: the one copy and paste use, and the Linux primary selection (#3143). */
final case class WindowClipboards(system: SystemClipboard[IO], primarySelection: PrimarySelectionLink)

object WindowClipboards:

  def resource(using Logger[IO]): Resource[IO, WindowClipboards] =
    for
      system           <- Resource.eval(SystemClipboards.forWindow)
      primarySelection <- PrimarySelectionLink.forWindow
    yield WindowClipboards(system, primarySelection)
