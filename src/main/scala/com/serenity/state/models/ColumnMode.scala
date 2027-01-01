package com.serenity.state.models

import com.serenity.config.AppConfig

/** Which documents are set in columns: with column mode and word wrap on, all but code, as with the wrap column. */
object ColumnMode:

  def isOn(config: AppConfig): Boolean =
    config.surfaceConfig.columnModeEnabled && config.surfaceConfig.wordWrapEnabled

  def shows(state: AppState, buffer: Buffer): Boolean =
    isOn(state.persisted.config) && EditingContext.bufferKind(buffer).isProse

  /** For the document in `paneId`; an empty pane is as column mode is. */
  def showsIn(state: AppState, paneId: PaneId): Boolean =
    isOn(state.persisted.config) &&
      state.persisted.layout.editorPanes
        .get(paneId)
        .flatMap(_.bufferId)
        .flatMap(state.persisted.buffers.get)
        .forall(shows(state, _))

  def panes(state: AppState): Set[PaneId] =
    if isOn(state.persisted.config) then state.persisted.layout.editorPanes.keySet.filter(showsIn(state, _))
    else Set.empty
