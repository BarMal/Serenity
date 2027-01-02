package com.serenity.state.manager

import com.serenity.state.models.{AppState, BufferId, CursorPosition, ViewportPlacement}
import com.serenity.state.reducers.ModalEventReducer
import com.serenity.ui.layout.WrappedLineCache

object FindViewport:

  /** Places `bufferId`'s viewport so the match an open find has on screen shows, as a caret on it would, leaving the
    * caret where it is: find as you type moves the view, never the caret, until a match is taken.
    */
  def showingMatch(
    state: AppState,
    bufferId: BufferId,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
  ): AppState =
    (for
      shown  <- ModalEventReducer.shownFindMatch(state)
      buffer <- state.persisted.buffers.get(bufferId)
    yield
      val placed = CursorViewport
        .placementFor(buffer, state, CursorPosition(shown.line, shown.column), wrapCache)
        .copy(placement = ViewportPlacement.Placed)
      state.copy(persisted =
        state.persisted.copy(buffers = state.persisted.buffers + (bufferId -> buffer.copy(viewport = placed)))
      )
    ).getOrElse(state)
