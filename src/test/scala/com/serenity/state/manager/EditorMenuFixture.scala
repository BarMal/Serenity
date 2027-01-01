package com.serenity.state.manager

import com.serenity.state.models.{AppState, CursorPosition}
import com.serenity.state.reducers.Transition
import com.serenity.ui.layout.ScreenPosition

/** A right click on the text of the active pane, for suites outside this package. */
private[serenity] object EditorMenuFixture:

  def opened(state: AppState): AppState =
    val target = for
      paneId <- state.persisted.layout.activeEditorPaneId
      buffer <- state.activeBuffer
    yield (paneId, buffer, CursorPosition(0, 4))
    Transition.run(state)(EditorContextMenuHitTesting.open(target, pointer = Some(ScreenPosition(30, 8)))).state
