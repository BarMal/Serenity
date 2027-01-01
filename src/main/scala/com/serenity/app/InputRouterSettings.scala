package com.serenity.app

import cats.effect.IO
import com.serenity.config.AppConfig
import com.serenity.input.InputRouter
import com.serenity.keystroke.events.Event
import com.serenity.state.models.{AppState, MenuBarState}

/** What the window and terminal handlers read on their own threads, kept on the router: the config's cursor-peek
  * signals, summon chord and wheel lines, and whether a menu bar is drawn for Alt to show and open.
  */
object InputRouterSettings:

  def apply(router: InputRouter[IO, Event], config: AppConfig): IO[Unit] =
    router.setCursorPeekEnabled(config.surfaceConfig.commandRunnerCursorPeekEnabled) >>
      router.setSummonConfig(config.summon) >>
      router.setWheelScrollLines(config.inputConfig.wheelScrollLines)

  /** The config's settings and the menu bar's presence as `state` has them. */
  def followed(router: InputRouter[IO, Event], state: AppState): IO[Unit] =
    apply(router, state.persisted.config) >>
      router.setMenuBarKeysEnabled(state.runtime.menuBar.presence != MenuBarState.Presence.Absent)

  /** Follows every commit that replaces the config -- a file reload or a Settings edit -- so the next input already
    * reads the new values, rather than the one after the next input batch.
    */
  def follow(router: InputRouter[IO, Event])(before: AppState, after: AppState): IO[Unit] =
    IO.whenA(before.persisted.config ne after.persisted.config)(apply(router, after.persisted.config))
