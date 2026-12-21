package com.serenity.state.manager

import com.serenity.keystroke.events.TextEntryEvent
import com.serenity.state.models.*
import com.serenity.state.reducers.EditorEventReducer
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.{
  CellMetrics,
  ColumnPaging,
  LayoutEngine,
  ProseColumn,
  RichTextContext,
  TextLayoutSnapshot,
  ViewportSize,
  VisualRowCounts,
  WrappedLineCache
}

/** Builds, at the effect boundary, the immutable navigation geometry a vertical cursor move needs. This is the font
  * lookup, cell-metric and text-layout-snapshot work the reducer used to do inline; keeping it here leaves the reducer
  * a pure function of state and geometry.
  */
object EditorGeometryProducer:

  /** Logical lines of context to keep above the cursor when building the navigation window (see [[forBuffer]]). A
    * single UP move only needs the line directly above, so a small margin is plenty; keeping it small also keeps the
    * accumulate-until-budget walk below from being pushed off the cursor's own line by a run of wrapped lines above it.
    */
  private val NavigationWindowMarginLines = 2

  /** Visual rows of context to keep above the cursor's own row when the window has to start part-way into a wrapped
    * line (see [[forBuffer]]). One row is all an UP move reads; the rest is slack so a rounding difference between this
    * measurement and the snapshot's own wrapping cannot strand the cursor on the window's first row.
    */
  private val NavigationWindowMarginRows = 4

  /** `rowsAbove` is how many visual rows of context above the cursor's own row the caller needs the window to cover.
    * The default is all a single Up step reads. A page move reads a whole screenful in the direction it travels, and
    * the window is anchored near the cursor, so it asks for one explicitly -- otherwise PageUp's target row falls
    * outside the geometry and page navigation drops to the logical-line fallback it is trying to replace.
    */
  def forPane(
    state: AppState,
    paneId: PaneId,
    rowsAbove: Int = NavigationWindowMarginRows,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
  ): Option[EditorGeometry] =
    state.persisted.layout.editorPanes
      .get(paneId)
      .flatMap(_.bufferId)
      .flatMap(state.persisted.buffers.get)
      .map(buffer => forBuffer(state, buffer, rowsAbove, wrapCache))

  /** The one place production code decides whether/how much geometry a `TextEntryEvent` dispatch needs, so the shell
    * (`EditorPaneComponent`) and its test-only stand-in (`VerticalNavSupport`) build it identically instead of each
    * reimplementing the classification (#1676). The classification itself -- whether an event needs geometry at all,
    * and a page-sized window versus the smaller default -- is [[EditorEventReducer.geometryRequirement]], pure reducer
    * logic that never touches AWT or the layout engine; only the actual measurement happens here, at the boundary.
    */
  def forEvent(
    event: TextEntryEvent,
    state: AppState,
    paneId: PaneId,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
  ): Option[EditorGeometry] =
    EditorEventReducer.geometryRequirement(event, state) match
      case EditorEventReducer.GeometryRequirement.NotNeeded => None
      case EditorEventReducer.GeometryRequirement.Default   => forPane(state, paneId, wrapCache = wrapCache)
      case EditorEventReducer.GeometryRequirement.PageSized => pageSized(state, paneId, wrapCache)

  /** The window a page move in `paneId` lays out before it moves the caret: a screen above it and the rows below. */
  def pageSized(state: AppState, paneId: PaneId, wrapCache: WrappedLineCache): Option[EditorGeometry] =
    // A page is a screen's height, which holds more rows than the code grid's count when the buffer's rows are shorter
    // than the grid's.
    val visibleRows =
      state.persisted.layout.editorPanes
        .get(paneId)
        .flatMap(_.bufferId)
        .flatMap(state.persisted.buffers.get)
        .map(buffer =>
          math.max(
            math.max(1, buffer.viewport.visibleLines),
            CursorViewport.rowsThatFit(buffer, state, wrapCache.layoutMemos)
          )
        )
        .getOrElse(1)
    forPane(state, paneId, rowsAbove = visibleRows, wrapCache = wrapCache)

  private def forBuffer(
    state: AppState,
    buffer: Buffer,
    rowsAbove: Int,
    wrapCache: WrappedLineCache
  ): EditorGeometry =
    val surfaceConfig = state.persisted.config.surfaceConfig
    if surfaceConfig.columnModeEnabled && surfaceConfig.wordWrapEnabled then columnGeometry(state, buffer, wrapCache)
    else rowWindowGeometry(state, buffer, rowsAbove, wrapCache)

  /** In column mode a move by column needs to know where columns break, which depends on how tall each row is. The
    * window is the cursor's column with the one before and the one after, laid out by the same pager the painter and
    * the viewport use, and carries where each of those columns starts.
    */
  private def columnGeometry(state: AppState, buffer: Buffer, wrapCache: WrappedLineCache): EditorGeometry =
    val fontConfig = state.persisted.config.editorConfig.fontConfig
    val font       = FontLoader.previewSpecForRole(fontConfig, buffer.typographyRole)
    val isTui      = state.runtime.capabilities.isCellGrid
    val metrics = if isTui then CellMetrics.cellUnit else TextLayoutSnapshot.cellMetricsOf(font, wrapCache.layoutMemos)
    val panelWidthColumns = effectivePanelWidth(state, buffer)
    val panelWidthPx =
      if isTui then panelWidthColumns * CellMetrics.cellUnit.charWidth
      else TextLayoutSnapshot.gridWrapWidthPx(panelWidthColumns, fontConfig, wrapCache.layoutMemos)
    val cellMetricsOverride = if isTui then Some(CellMetrics.cellUnit) else None
    val visibleLines =
      math.max(1, CursorViewport.rowsDrawnPerScreen(buffer.viewport, fontConfig, font, isTui, wrapCache.layoutMemos))
    val pager = CursorViewport
      .columnPagerFor(buffer, state, panelWidthPx, font, visibleLines, cellMetricsOverride, isTui, wrapCache)
    val cursor = buffer.editing.cursorPositions.headOption.getOrElse(CursorPosition(0, 0))
    val cursorRow = TextLayoutSnapshot.visualLineIndexForCursor(
      buffer.document.content.getLine(cursor.line).getOrElse(""),
      cursor.column,
      panelWidthPx,
      font,
      wordWrapEnabled = true,
      cellMetricsOverride = cellMetricsOverride,
      forceCellLayout = isTui,
      rowAffinity = cursor.rowAffinity,
      wrapCache = wrapCache,
      bufferLine = cursor.line,
      richText = pager.richText
    )
    val starts  = pager.startsThrough(ColumnPaging.ColumnStart(cursor.line, cursorRow))
    val columns = pager.fill(starts(math.max(0, starts.length - 2)), 3)
    val breaks  = columns.scanLeft(0)(_ + _.length).dropRight(1)
    EditorGeometry(NavigationGeometry(columns.flatten, breaks), metrics.charWidth, panelWidthColumns)

  private def rowWindowGeometry(
    state: AppState,
    buffer: Buffer,
    rowsAbove: Int,
    wrapCache: WrappedLineCache
  ): EditorGeometry =
    val font    = FontLoader.previewSpecForRole(state.persisted.config.editorConfig.fontConfig, buffer.typographyRole)
    val isTui   = state.runtime.capabilities.isCellGrid
    val metrics = if isTui then CellMetrics.cellUnit else TextLayoutSnapshot.cellMetricsOf(font, wrapCache.layoutMemos)
    val panelWidthColumns = effectivePanelWidth(state, buffer)
    // TUI mode's terminal cell is 1px wide by definition, not `font`'s measured pixel width -- `font` is never
    // actually rendered with in TUI mode (`TuiRuntime.CellFont`'s doc comment), so wrapping geometry for it here must
    // agree with `TerminalAnsiDiff`'s cell grid, not a pixel measurement of an inert AWT font.
    val panelWidthPx =
      if isTui then panelWidthColumns * CellMetrics.cellUnit.charWidth
      else
        TextLayoutSnapshot.gridWrapWidthPx(
          panelWidthColumns,
          state.persisted.config.editorConfig.fontConfig,
          wrapCache.layoutMemos
        )
    // Build the geometry over a window centred on the cursor rather than pinned to the viewport's top line. Pinning to
    // the top let a single heavily-wrapped line there fill the whole visual-row budget, so the cursor's own line fell
    // out of the geometry entirely -- `moveVertical`/`visualLineFor` then found nothing and vertical navigation dropped
    // to naive char-grid movement that mis-wraps prose (the "stuck"/jumpy cursor past the first screenful). Starting a
    // couple of lines above the cursor keeps an UP neighbour in range, and a budget of a few screenfuls of visual rows
    // covers the cursor and its DOWN neighbours while staying bounded on huge documents.
    //
    // The window is anchored on the cursor's own *visual* row, not merely its logical line: one prose paragraph wraps
    // into far more rows than that budget, so a window that always started at the top of a logical line left the
    // cursor's row past the end of the budget for any cursor deep inside a long paragraph -- `visualLineFor` and
    // `moveVertical` then found nothing and Up/Down/Home/End fell back to naive char-grid movement, which is the
    // "wrapped navigation moves by logical line" bug in a real prose document.
    val wordWrapEnabled = state.persisted.config.surfaceConfig.wordWrapEnabled
    val cursor          = buffer.editing.cursorPositions.headOption.getOrElse(CursorPosition(0, 0))
    // Every logical line is at least one visual row, so walking back `rowsAbove` logical lines always reaches far
    // enough to offer `rowsAbove` rows of context; `windowTopVisualLine` below then trims the excess. The window's
    // budget has to hold that context as well as the rows below the cursor it already covered.
    val marginLines         = math.max(NavigationWindowMarginLines, rowsAbove)
    val windowTopLine       = math.max(0, cursor.line - marginLines)
    val windowBudget        = math.max(24, rowsAbove + buffer.viewport.visibleLines * 3)
    val cellMetricsOverride = if isTui then Some(CellMetrics.cellUnit) else None
    val dropCapsEnabled     = state.persisted.config.documentConfig.dropCapsEnabled
    val markdownViewMode    = state.persisted.config.inlineMarkdownViewMode
    val tabSize             = buffer.effectiveIndentation(state.persisted.config.indentation).tabSize
    val fontFallback        = state.persisted.config.editorConfig.fontConfig.fallback
    val headings            = state.effectiveHeadingSettings
    val openings            = buffer.effectiveOpenings(state.persisted.config.openingsConfig)
    val visualRows =
      VisualRowCounts.forBuffer(
        buffer,
        panelWidthPx,
        font,
        cellMetricsOverride,
        forceCellLayout = isTui,
        wrapCache,
        dropCapsEnabled,
        markdownViewMode,
        tabSize,
        headings = headings,
        openings = openings,
        dropCapGapEm = state.persisted.config.documentConfig.dropCapGapEm,
        fallback = fontFallback,
        markdownLiveOnCells = state.persisted.config.documentConfig.markdownLiveInTerminal
      )
    val cursorRowInWindow =
      if !wordWrapEnabled then cursor.line - windowTopLine
      else
        visualRows.rowsBetween(windowTopLine, cursor.line) +
          TextLayoutSnapshot.visualLineIndexForCursor(
            buffer.document.content.getLine(cursor.line).getOrElse(""),
            cursor.column,
            panelWidthPx,
            font,
            wordWrapEnabled = true,
            cellMetricsOverride = cellMetricsOverride,
            forceCellLayout = isTui,
            wrapCache = wrapCache,
            bufferLine = cursor.line,
            richText = RichTextContext
              .forBuffer(
                buffer,
                font,
                dropCapsEnabled,
                markdownViewMode,
                isTui,
                wrapCache,
                tabSize = tabSize,
                headings = headings,
                openings = openings,
                dropCapGapEm = state.persisted.config.documentConfig.dropCapGapEm,
                fallback = fontFallback,
                markdownLiveOnCells = state.persisted.config.documentConfig.markdownLiveInTerminal
              )
          )
    val windowTopVisualLine = math.max(0, cursorRowInWindow - rowsAbove)
    // Without rich text a snapshot folds each line into exactly the rows `visualRows` counts, so the window can start
    // at the line holding its first row instead of wrapping every line above it only to drop them.
    val (snapshotTopLine, snapshotTopVisualLine) =
      if wordWrapEnabled && buffer.richText.richTextDocument.isEmpty then
        visualRows.rowBelow(windowTopLine, windowTopVisualLine).getOrElse((windowTopLine, windowTopVisualLine))
      else (windowTopLine, windowTopVisualLine)
    val snapshot =
      TextLayoutSnapshot.fromBuffer(
        buffer.copy(viewport =
          buffer.viewport.copy(
            leftColumn = 0,
            topLine = snapshotTopLine,
            topVisualLine = snapshotTopVisualLine,
            visibleLines = windowBudget
          )
        ),
        panelWidthPx,
        font,
        wordWrapEnabled = wordWrapEnabled,
        cellMetricsOverride = cellMetricsOverride,
        forceCellLayout = isTui,
        // Same prose zoom as the render path so navigation caret advances match the drawn glyphs.
        proseScale = com.serenity.ui.theme.RichTextStyling.proseZoom(font.sizePt),
        dropCapsEnabled = state.persisted.config.documentConfig.dropCapsEnabled,
        wrapCache = wrapCache,
        markdownViewMode = markdownViewMode,
        tabSize = tabSize,
        headings = headings,
        openings = openings,
        dropCapGapEm = state.persisted.config.documentConfig.dropCapGapEm,
        fallback = fontFallback,
        markdownLiveOnCells = state.persisted.config.documentConfig.markdownLiveInTerminal
      )
    // With word wrap a page is a screen's height of the rows as they paint (#1917); without it, a screen of lines.
    val paging = Option.when(wordWrapEnabled)(
      RowPaging(
        CursorViewport.paneHeightPxFor(
          buffer.viewport,
          state.persisted.config.editorConfig.fontConfig,
          isTui,
          wrapCache.layoutMemos
        ),
        RowStacking(snapshot.lineHeightPx, snapshot.usesMeasuredLayout)
      )
    )
    EditorGeometry(snapshot.navigationGeometry, metrics.charWidth, panelWidthColumns, paging)

  /** The width in cells the wrapped navigation geometry is built at. Multi-column e-reader layout (issue #1338, Phase 2
    * / slice 3): vertical navigation steps through the visual-line stream this geometry exposes, so in column mode it
    * must fold lines at the SAME narrow column width the columns are actually rendered at
    * (`RendererPaneSetup.snapshotForBuffer`) and the viewport anchored to (`CursorViewport.adjustForCursorColumnMode`)
    * -- otherwise a line that wraps inside a column stays one row here and Down skips its wrapped remainder onto the
    * wrong buffer line. Off the column path (or when the pane's full width is unknown, e.g. a reducer test with no
    * laid-out window), this is exactly the full editor-panel width used before.
    */
  private def effectivePanelWidth(state: AppState, buffer: Buffer): Int =
    val surfaceConfig    = state.persisted.config.surfaceConfig
    val columnModeActive = surfaceConfig.columnModeEnabled && surfaceConfig.wordWrapEnabled
    columnWidthForBuffer(state, buffer).filter(_ => columnModeActive).getOrElse(fullPanelWidth(state, buffer))

  /** The text width of the pane showing `buffer` -- the active pane when none does -- which is the whole text area
    * while one pane fills the workspace.
    */
  private def fullPanelWidth(state: AppState, buffer: Buffer): Int =
    val viewportSize = state.runtime.viewportSize.getOrElse(ViewportSize(80, 24))
    val layout       = LayoutEngine.calculateLayout(state, viewportSize)
    val panes        = LayoutEngine.calculateEditorPaneLayouts(state, layout)
    val own = state.persisted.layout.orderedPaneIds.find(id =>
      state.persisted.layout.editorPanes.get(id).exists(_.bufferId.contains(buffer.id))
    )
    own
      .orElse(state.persisted.layout.activeEditorPaneId)
      .flatMap(panes.get)
      .fold(layout.editorPanelRect.width)(_.contentRect.width)

  /** One column's TEXT width in cells for `buffer`'s own pane, derived the same way
    * `CursorViewport.adjustForCursorColumnMode` (via `columnCountForBuffer`) and `RendererPaneSetup` do -- the count
    * from `LayoutEngine.resolvedColumnCount` and the width from `LayoutEngine.columnWidthCellsForCount` of the pane's
    * full content width (issue #1338 slice 4's count-driven seam), MINUS the per-column line-number rail
    * (`LayoutEngine.perColumnGutterWidth`, issue #1338 slice 2), so nav folds lines at exactly the width the column's
    * text is rendered and wrapped at. The rail is 0 cells when line numbers are off, leaving the full column width.
    * `None` when there is no laid-out window (`runtime.viewportSize` unset) or the buffer's pane cannot be found, so
    * the caller falls back to the full panel width.
    */
  private def columnWidthForBuffer(state: AppState, buffer: Buffer): Option[Int] =
    val surfaceConfig = state.persisted.config.surfaceConfig
    state.runtime.viewportSize.flatMap { viewportSize =>
      val calculated  = LayoutEngine.calculateLayoutWithUI(state, viewportSize)
      val paneLayouts = LayoutEngine.calculateEditorPaneLayouts(state, calculated)
      state.persisted.layout.editorPanes
        .collectFirst {
          case (paneId, pane) if pane.bufferId.contains(buffer.id) =>
            paneLayouts.get(paneId).map(_.contentRect.width)
        }
        .flatten
        .filter(_ > 0)
        .map { contentWidth =>
          val count     = LayoutEngine.resolvedColumnCount(contentWidth, surfaceConfig, ProseColumn.wrapCells(state))
          val bandWidth = LayoutEngine.columnWidthCellsForCount(contentWidth, count, surfaceConfig.columnGap)
          (bandWidth - LayoutEngine.perColumnGutterWidth(state)).max(1)
        }
    }
