package com.serenity.state.reducers

import com.serenity.state.models.*
import com.serenity.ui.theme.Theme

object ThemeStateReducer:

  /** The theme settings name for the other brightness, so a toggle and its return are the user's two choices. A theme
    * is judged by its page, not its name.
    */
  def toggleTarget(state: AppState): String =
    val follow = state.persisted.config.themeFollowConfig
    if isDark(state.persisted.theme) then follow.lightTheme else follow.darkTheme

  private def isDark(theme: Theme): Boolean =
    Theme.luminance(theme.background) < Theme.EqualContrastLuminanceThreshold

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
