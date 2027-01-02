package com.serenity.app

import cats.effect.IO
import com.serenity.config.AppConfig
import com.serenity.input.InputRouter
import com.serenity.keystroke.events.Event
import com.serenity.state.models.AppState

/** What the window and terminal handlers read of the config on their own threads, kept on the router. */
object InputRouterSettings:

  def apply(router: InputRouter[IO, Event], config: AppConfig): IO[Unit] =
    router.setCursorPeekEnabled(config.surfaceConfig.commandRunnerCursorPeekEnabled) >>
      router.setSummonConfig(config.summon) >>
      router.setWheelScrollLines(config.inputConfig.wheelScrollLines)

  /** Follows every commit that replaces the config -- a file reload or a Settings edit -- so the next input already
    * reads the new values, rather than the one after the next input batch.
    */
  def follow(router: InputRouter[IO, Event])(before: AppState, after: AppState): IO[Unit] =
    IO.whenA(before.persisted.config ne after.persisted.config)(apply(router, after.persisted.config))
