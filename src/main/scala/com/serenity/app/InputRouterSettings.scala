package com.serenity.app

import cats.effect.IO
import com.serenity.input.InputRouter
import com.serenity.keystroke.events.Event
import com.serenity.state.models.{AppState, MenuBarState}

/** What the window's key handling reads from the state as each key arrives: whether the cursor-peek signals are wanted,
  * the summon chord, and whether a menu bar is drawn for Alt to show and open.
  */
private[app] object InputRouterSettings:

  def followed(router: InputRouter[IO, Event], state: AppState): IO[Unit] =
    router.setCursorPeekEnabled(state.persisted.config.surfaceConfig.commandRunnerCursorPeekEnabled) >>
      router.setSummonConfig(state.persisted.config.summon) >>
      router.setMenuBarKeysEnabled(state.runtime.menuBar.presence != MenuBarState.Presence.Absent)
