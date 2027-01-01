package com.serenity.input

import cats.effect.{IO, Resource}
import com.serenity.state.models.AppState
import com.serenity.state.reducers.PrimarySelection
import org.typelevel.log4cats.Logger

/** What the input loop needs of the primary selection (#3143): where a middle click reads it, and where each applied
  * batch offers the selection it leaves.
  */
final case class PrimarySelectionLink(clipboard: Option[SystemClipboard[IO]], offer: String => IO[Unit]):

  /** Where a middle click reads it in `state`: nowhere with the setting off, which applies without a restart. */
  def readableIn(state: AppState): Option[SystemClipboard[IO]] =
    clipboard.filter(_ => state.persisted.config.inputConfig.primarySelection)

  /** Offers the selection a batch leaves, when it may have changed. */
  def offerChanged(before: AppState, after: AppState): IO[Unit] =
    if readableIn(after).isEmpty || !PrimarySelection.mayDiffer(before, after) then IO.unit
    else PrimarySelection.textOf(after).fold(IO.unit)(offer)

object PrimarySelectionLink:

  /** A host with no primary selection: macOS, Windows, a terminal, or the setting off. */
  val none: PrimarySelectionLink = PrimarySelectionLink(None, _ => IO.unit)

  /** The window's: its primary selection where the desktop has one, written once each selection settles. The window
    * system's own clipboard and primary selection are as [[SystemClipboards.primaryForWindow]] takes them.
    */
  def forWindow(
    windowClipboard: Option[SystemClipboard[IO]],
    windowPrimary: Option[SystemClipboard[IO]]
  )(using Logger[IO]): Resource[IO, PrimarySelectionLink] =
    Resource.eval(SystemClipboards.primaryForWindow(windowClipboard, windowPrimary)).flatMap {
      case None => Resource.pure(none)
      case Some(primary) =>
        PrimarySelectionExport
          .resource(primary.writeText)
          .map(exporter => PrimarySelectionLink(Some(primary), exporter.offer))
    }
