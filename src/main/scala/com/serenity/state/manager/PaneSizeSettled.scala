package com.serenity.state.manager

import com.serenity.state.models.{AppState, BufferId, EditingContext, PaneId, Viewport, ViewportPlacement}
import com.serenity.ui.layout.{ChromeLayoutMemo, LayoutEngine, ViewportSize, WrappedLineCache}

/** Keeps the size each buffer's viewport records in step with its pane. The window's size is not all that decides it:
  * the config does too (#3278), and so do docked panels, splits, the tab strip, the digits a line number takes and
  * which document a pane shows (#3285). A viewport left at the old size places the caret and the last screen in a pane
  * that is no longer there.
  */
private[manager] object PaneSizeSettled:

  /** `next` with every pane resized, if anything that decides a pane's size is not `previous`'s. A resized pane is
    * placed against its caret again, as a window resize does, unless the wheel had scrolled it away from there.
    */
  def settled(previous: AppState, next: AppState, wrapCache: WrappedLineCache): AppState =
    next.runtime.viewportSize
      .filter(windowSize => mayResize(previous, next, windowSize))
      .fold(next) { windowSize =>
        val sized = LayoutEngine.syncViewportDimensions(next, windowSize)
        val moved = sized.persisted.buffers.collect {
          case (id, buffer) if next.persisted.buffers.get(id).exists(was => !sameSize(was.viewport, buffer.viewport)) =>
            id
        }
        if moved.isEmpty then next else moved.foldLeft(sized)(placed(_, _, wrapCache))
      }

  private def mayResize(previous: AppState, next: AppState, windowSize: ViewportSize): Boolean =
    !ChromeLayoutMemo.sameInputs(previous, next, windowSize) ||
      ((previous.persisted.buffers ne next.persisted.buffers) && shownProse(previous) != shownProse(next))

  /** Which panes show prose, which alone is set in the prose column. */
  private def shownProse(state: AppState): Set[PaneId] =
    state.persisted.layout.editorPanes.collect {
      case (paneId, pane)
          if pane.bufferId.flatMap(state.persisted.buffers.get).exists(EditingContext.bufferKind(_).isProse) =>
        paneId
    }.toSet

  private def sameSize(a: Viewport, b: Viewport): Boolean =
    a.visibleLines == b.visibleLines && a.visibleColumns == b.visibleColumns

  private def placed(state: AppState, id: BufferId, wrapCache: WrappedLineCache): AppState =
    if state.persisted.buffers.get(id).exists(_.viewport.placement == ViewportPlacement.Scrolled) then state
    else CursorViewport.placed(state, id, wrapCache)
