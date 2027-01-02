package com.serenity.state.reducers

import com.serenity.state.models.*
import com.serenity.ui.theme.{Theme, ThemeTone}

object ThemeStateReducer:

  /** The theme settings name for the other tone, so a toggle and its return are the user's two choices. */
  def toggleTarget(state: AppState): String =
    val follow = state.persisted.config.themeFollowConfig
    state.persisted.theme.tone match
      case ThemeTone.Dark  => follow.lightTheme
      case ThemeTone.Light => follow.darkTheme

  def applyTheme(theme: Theme, state: AppState): ReducerResult =
    ReducerResult.noEffects(state.copy(persisted = state.persisted.copy(theme = theme)))

  def withAvailableThemeNames(names: List[String], state: AppState): ReducerResult =
    ReducerResult.noEffects(
      state.copy(runtime =
        state.runtime.copy(themeDiscovery = state.runtime.themeDiscovery.copy(availableThemeNames = names))
      )
    )

  def withRequestedTheme(themeName: String, state: AppState): ReducerResult =
    ReducerResult.noEffects(
      state.copy(runtime =
        state.runtime.copy(themeDiscovery = state.runtime.themeDiscovery.copy(requestedThemeName = Some(themeName)))
      )
    )

  /** [[applyTheme]] for a load that finished off the dispatcher -- dropped if a newer theme was requested meanwhile. */
  def applyRequestedTheme(requestedName: String, theme: Theme, state: AppState): AppState =
    if isLatestRequest(requestedName, state) then applyTheme(theme, state).state else state

  private def isLatestRequest(requestedName: String, state: AppState): Boolean =
    state.runtime.themeDiscovery.requestedThemeName.contains(requestedName)
