package com.serenity.state.manager

import cats.effect.{IO, Ref}
import com.serenity.state.models.AppState

/** The state the frame on screen was drawn from. A pointer aims at what is on screen, and the state can have moved on
  * from it: a click under typewriter scrolling moves the text at once, and the frame showing that follows (#3297).
  */
final private[manager] class ShownState private (screen: Ref[IO, IO[Option[AppState]]]):

  def follow(onScreen: IO[Option[AppState]]): IO[Unit] = screen.set(onScreen)

  /** The state on screen, unless nothing has been shown yet or the window has changed size since. */
  def forWindowOf(current: AppState): IO[Option[AppState]] =
    screen.get.flatten.map(_.filter(_.runtime.viewportSize == current.runtime.viewportSize))

private[manager] object ShownState:
  def unsafe(): ShownState = new ShownState(Ref.unsafe(IO.none))
