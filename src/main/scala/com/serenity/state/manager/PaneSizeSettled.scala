package com.serenity.state.manager

import com.serenity.state.models.{AppState, BufferId, Viewport, ViewportPlacement}
import com.serenity.ui.layout.{LayoutEngine, WrappedLineCache}

/** Keeps the size each buffer's viewport records in step with its pane. The window's size is not all that decides it:
  * margins, pane headers, line numbers and the rest of the config do too, and a viewport left at the old size places
  * the caret and the last screen in a pane that is no longer there (#3278).
  */
private[manager] object PaneSizeSettled:

  /** `next` with every pane resized, if its config is not `previous`'s. A resized pane is placed against its caret
    * again, as a window resize does, unless the wheel had scrolled it away from there.
    */
  def settled(previous: AppState, next: AppState, wrapCache: WrappedLineCache): AppState =
    next.runtime.viewportSize
      .filter(_ => previous.persisted.config ne next.persisted.config)
      .fold(next) { windowSize =>
        val sized = LayoutEngine.syncViewportDimensions(next, windowSize)
        val moved = sized.persisted.buffers.collect {
          case (id, buffer) if next.persisted.buffers.get(id).exists(was => !sameSize(was.viewport, buffer.viewport)) =>
            id
        }
        if moved.isEmpty then next else moved.foldLeft(sized)(placed(_, _, wrapCache))
      }

  private def sameSize(a: Viewport, b: Viewport): Boolean =
    a.visibleLines == b.visibleLines && a.visibleColumns == b.visibleColumns

  private def placed(state: AppState, id: BufferId, wrapCache: WrappedLineCache): AppState =
    if state.persisted.buffers.get(id).exists(_.viewport.placement == ViewportPlacement.Scrolled) then state
    else CursorViewport.placed(state, id, wrapCache)
