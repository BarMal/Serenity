package com.serenity

import cats.effect.{IO, Resource}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, DockedCornerStyle, PaneHeaderStyle}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.models.AppState
import com.serenity.testkit.{SharedDictionary, TestMeasure}
import org.typelevel.log4cats.{Logger, LoggerFactory}

/** The states and managers specs about line numbers, pane headers, the status bar and the tab strip start from:
  * [[AppState.initial]] and [[AppState.empty]] on the conventional layout, since the app's own default is the minimal
  * one with none of them.
  *
  * Docked chrome is flush here: those specs pin where each element sits against the window, and the inset that
  * `floating` adds has specs of its own (`FloatingChromeInsetSpec`).
  */
object ChromeOn:

  val config: AppConfig = AppConfig.conventional.withDockedCornerStyle(DockedCornerStyle.Flush)

  /** The same, with pane headers in the filled look, for specs that pin its colours or its title's plain weight. */
  val filledHeaders: AppConfig = config.withPaneHeaderStyle(PaneHeaderStyle.Filled)

  def initial(using Balance): AppState = AppState.initial(config)

  def initialWithFilledHeaders(using Balance): AppState = AppState.initial(filledHeaders)

  def stateManager(logger: Logger[IO])(using Balance, LoggerFactory[IO]): Resource[IO, StateManager] =
    StateManager.apply(
      logger,
      initialConfig = config,
      dictionaryCache = SharedDictionary.default,
      layoutMeasurerFor = TestMeasure.layoutMeasurerFor
    )

  def empty: AppState = AppState.empty(config)
