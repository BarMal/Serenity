package com.serenity.state.manager

import com.serenity.config.AppConfig
import com.serenity.state.models.{AppState, Modal, SurfaceContent, UiSurface}
import com.serenity.state.reducers.SettingsPreviewReducer

/** The pure state changes a config update makes; `StateManagerConfigEffects` commits them and persists the file. */
private[manager] object ConfigTransitions:

  /** The whole state change of a config update: the new config, the live command runner, an open command picker's
    * runner and the contextual toolbar refreshed for it, and `syncState`.
    */
  def configTransition(
    model: Model,
    update: AppConfig => AppConfig,
    syncState: (AppState, AppConfig) => AppState
  ): Model =
    val config = update(model.app.persisted.config)
    model.copy(app = syncState(configUpdated(model.app, _ => config), config))

  /** `loaded` as the live config, unless it already is or a change made here since `base` would be undone by it.
    *
    * A preview is not a change made here: the file is compared with the config the preview began from. If it differs,
    * the preview ends and `loaded` replaces both, so that Escape has nothing stale to put back and the file's edit is
    * not lost. Re-running the previewed command against a config it was not chosen over would be a guess.
    */
  def reloaded(state: AppState, base: Option[AppConfig], loaded: AppConfig): AppState =
    state.runtime.pendingSetting match
      case Some(pending) =>
        if pending.committedConfig == loaded || base.exists(_ != pending.committedConfig) then state
        else
          val rebased = pending.copy(committedConfig = loaded)
          SettingsPreviewReducer.revert(state.copy(runtime = state.runtime.copy(pendingSetting = Some(rebased)))).state
      case None =>
        val live = state.persisted.config
        if live == loaded || base.exists(_ != live) then state else configUpdated(state, _ => loaded)

  def configUpdated(state: AppState, update: AppConfig => AppConfig): AppState =
    val config = update(state.persisted.config)
    withUpdatedRunnerConfig(state.copy(persisted = state.persisted.copy(config = config)), config)

  def withUpdatedRunnerConfig(state: AppState, config: AppConfig): AppState =
    val commandRunnerSurfaceId = state.commandRunnerSurface.map(_.id)
    val updatedRunner =
      state.commandRunnerSurface.flatMap { surface =>
        surface.content match
          case SurfaceContent.CommandPalette(runner) =>
            Some(runner.updateInputItems(config))
          case _ =>
            None
      }
    val updatedSurfaces = state.runtime.uiSurfaces.map {
      // When updatedRunner is None, .fold falls back to the surface unchanged -- the same outcome the
      // original `if updatedRunner.isDefined` guard produced by skipping to the `case other => other` tail.
      case current if commandRunnerSurfaceId.contains(current.id) =>
        updatedRunner.fold(current)(runner => current.copy(content = SurfaceContent.CommandPalette(runner)))
      case current @ UiSurface(_, SurfaceContent.ModalWorkflow(Modal.ListPicker(picker)), _, _) =>
        CommandRunnerOpening
          .withCommandRunnerUpdated(picker, state)(_.updateInputItems(config))
          .fold(current)(refreshed => current.copy(content = SurfaceContent.ModalWorkflow(Modal.ListPicker(refreshed))))
      case current @ UiSurface(_, SurfaceContent.ContextualToolbar(toolbarState), _, _) =>
        current.copy(
          content = SurfaceContent.ContextualToolbar(
            toolbarState.copy(displayMode = config.surfaceConfig.contextualToolbarDisplayMode)
          )
        )
      case other =>
        other
    }
    state.copy(runtime = state.runtime.copy(uiSurfaces = updatedSurfaces))
