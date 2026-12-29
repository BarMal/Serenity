package com.serenity.state.manager

import com.serenity.state.models.*
import com.serenity.ui.layout.{ColumnPaging, WrappedLineCache}

/** Keeps a wheel-scrolled pane from resting past the end of its document. The reducer cannot: how many rows the pane
  * fits and how the last paragraph wraps need font measurement, which belongs at the effect boundary (see
  * [[CursorViewport]]).
  */
object ScrollBoundary:

  /** Whether the wheel moves rows. Column mode turns whole pages instead ([[turnPage]]). */
  def scrollsByRows(state: AppState): Boolean =
    val surfaceConfig = state.persisted.config.surfaceConfig
    !(surfaceConfig.columnModeEnabled && surfaceConfig.wordWrapEnabled)

  /** Moves the pane `rows` on-screen rows down, or up when negative. A line that wraps into many rows is scrolled
    * through row by row, which a step of whole lines cannot do for a document of one long line.
    *
    * A step down stops at the last screen. Where the view already rests past it, as typewriter scrolling leaves it, a
    * step down stays there and a step up is no longer than any other: neither pulls the view back to the last screen.
    */
  def scrollRows(
    state: AppState,
    paneId: PaneId,
    rows: Int,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
  ): AppState =
    shownBuffer(state, paneId) match
      case Some(buffer) if rows != 0 =>
        val viewport = buffer.viewport
        val counts   = CursorViewport.visualRowsFor(buffer, state, wrapCache)
        if rows > 0 then
          val (line, row) = counts
            .rowBelow(viewport.topLine, viewport.topVisualLine + rows)
            .getOrElse((counts.lineCount - 1, Int.MaxValue))
          val moved = clampPane(withTop(state, buffer, line, row), paneId, wrapCache)
          if shownBuffer(moved, paneId).exists(isAbove(_, viewport)) then
            withTop(state, buffer, viewport.topLine, viewport.topVisualLine)
          else moved
        else
          val (line, row) =
            if viewport.topLine >= counts.lineCount then counts.rowAbove(counts.lineCount, -rows)
            else if -rows <= viewport.topVisualLine then (viewport.topLine, viewport.topVisualLine + rows)
            else counts.rowAbove(viewport.topLine, -rows - viewport.topVisualLine)
          withTop(state, buffer, line, row)
      case _ => state

  private def shownBuffer(state: AppState, paneId: PaneId): Option[Buffer] =
    state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId).flatMap(state.persisted.buffers.get)

  private def withTop(state: AppState, buffer: Buffer, line: Int, row: Int): AppState =
    val moved = buffer.copy(viewport = buffer.viewport.scrolledAwayTo(line, buffer.viewport.leftColumn, row))
    state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers + (buffer.id -> moved)))

  private def isAbove(buffer: Buffer, viewport: Viewport): Boolean =
    val top = buffer.viewport
    top.topLine < viewport.topLine || (top.topLine == viewport.topLine && top.topVisualLine < viewport.topVisualLine)

  /** Column mode's wheel (#2570): turns the pane one whole page forward, or back when `direction` is negative, and
    * leaves the caret where it is. Lands on the same page starts the caret anchors to, so the painter always draws a
    * page from its first column; a view resting between pages (restored from an older session) turns from the page
    * holding it.
    */
  def turnPage(
    state: AppState,
    paneId: PaneId,
    direction: Int,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
  ): AppState =
    shownBuffer(state, paneId) match
      case Some(buffer) if direction != 0 =>
        val viewport = buffer.viewport
        val pages    = CursorViewport.ColumnPages.of(buffer, state, wrapCache)
        val current  = pages.pageHolding(ColumnPaging.ColumnStart(viewport.topLine, viewport.topVisualLine))
        val target   = if direction > 0 then pages.nextPage(current) else pages.previousPage(current)
        val moved    = buffer.copy(viewport = viewport.scrolledAwayTo(target.line, 0, target.row))
        state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers + (buffer.id -> moved)))
      case _ => state

  def clampPane(state: AppState, paneId: PaneId, wrapCache: WrappedLineCache = WrappedLineCache.Uncached): AppState =
    val surfaceConfig = state.persisted.config.surfaceConfig
    val columnMode    = surfaceConfig.columnModeEnabled && surfaceConfig.wordWrapEnabled
    shownBuffer(state, paneId) match
      case Some(buffer) if !columnMode =>
        val viewport    = buffer.viewport
        val (line, row) = CursorViewport.clampedToLastScreen(buffer, state, wrapCache)
        if line == viewport.topLine && row == viewport.topVisualLine then state
        else withTop(state, buffer, line, row)
      case _ => state
