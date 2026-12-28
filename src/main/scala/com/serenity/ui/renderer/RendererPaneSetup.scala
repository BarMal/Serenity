package com.serenity.ui.renderer

import com.serenity.document.{KeywordHighlight, KeywordHighlights}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.manager.CursorViewport
import com.serenity.state.models.*
import com.serenity.ui.layout.*

/** Geometry for one editor pane's rendered content: which buffer line each visual row shows, plus per-buffer
  * comment/diagnostic annotations for the visible lines.
  */
final case class EditorPaneRenderPlan(
    workspaceLayout: EditorWorkspaceLayout,
    layoutContract: EditorLayoutContract,
    snapshots: Map[PaneId, TextLayoutSnapshot],
    // Multi-column e-reader layout (issue #1338, Phase 2 / slice 1): the ordered per-column placements a column-mode
    // pane paints side by side. Empty for a pane not in column mode, where `snapshots` alone drives painting exactly as
    // before.
    columnSnapshots: Map[PaneId, Vector[ColumnSnapshotPlacement]],
    annotations: Map[BufferId, BufferRenderAnnotations],
    // Where each pane that has a scrollbar sits in its document, in visual rows.
    scrolls: Map[PaneId, ScrollExtent] = Map.empty,
    // The scrollbar thumbs this frame's window fills over it as it is presented.
    thumbs: List[ThumbPaint] = Nil
):
  def paneLayouts: Map[PaneId, EditorPaneLayout] = workspaceLayout.paneLayouts

  def columnSnapshotsFor(paneId: PaneId): Vector[ColumnSnapshotPlacement] =
    columnSnapshots.getOrElse(paneId, Vector.empty)

  /** The snapshot each pane's row reuse is planned against: a column-mode pane's is every column's rows together
    * ([[ColumnPaneRows]]), the rest are [[snapshots]].
    */
  def recordSnapshots: Map[PaneId, TextLayoutSnapshot] =
    snapshots.map((paneId, snapshot) =>
      paneId -> ColumnPaneRows.flatSnapshot(columnSnapshotsFor(paneId)).getOrElse(snapshot)
    )

/** Per-pane geometry for this frame: which buffer line each visual row shows, to translate `Damage`'s buffer-line facts
  * into row indices, and the pixel band each row owns, to know what a preserved row's pixels actually cover.
  */
final case class PaneFrameRecord(
    bufferId: BufferId,
    rowBufferLines: Vector[Int],
    rowRects: Vector[PixelRect],
    overflowingRows: Set[Int],
    snapshot: TextLayoutSnapshot,
    // What each row paints over the document after its text -- a chapter ghost or the cursor readout (see
    // `RowOverlays`); empty when the pane paints neither.
    rowOverlays: Vector[Option[RowOverlay]] = Vector.empty
)

final case class BufferRenderAnnotations(
    commentsByLine: Map[Int, List[DocumentComment]],
    diagnosticsByLine: Map[Int, List[com.serenity.lsp.model.Diagnostic]],
    // See `SemanticTokensAvailability` for what each case means -- `Pending` (a request may still be in flight) is
    // deliberately distinct from `Unavailable` (confirmed no server/capability). AppState.semanticTokensAvailability
    // is where this is derived.
    semanticTokensAvailability: SemanticTokensAvailability,
    // A chapter note's overview, keyed by the blank buffer line it is painted faded on (see `ChapterGhosts`).
    ghostsByLine: Map[Int, String] = Map.empty,
    // Keyword occurrences painted while the notes pane is open on the document (see `KeywordHighlights`).
    keywordsByLine: Map[Int, List[KeywordHighlight]] = Map.empty
)

/** Answers "what does each pane's content look like this frame": the per-frame [[EditorPaneRenderPlan]] (buffer layout
  * snapshots + visible annotations), the buffer text layout snapshot each pane paints from, and the [[PaneFrameRecord]]
  * geometry [[RendererFramePlanner]] plans row reuse against. Upstream of the actual paint calls in
  * [[RendererPaneContent]].
  */
object RendererPaneSetup:

  def renderSpacerColumns(state: AppState, context: RenderContext, contract: EditorLayoutContract): Unit =
    val surface = context.surface
    surface.setBackgroundColor(state.persisted.theme.margin)
    contract.sideSpacerRects
      .filter(rect => rect.width > 0 && rect.height > 0)
      .foreach(rect => surface.fillRect(rect.x, rect.y, rect.width, rect.height, ' '))

  def prepareEditorPaneRenderPlan(
    state: AppState,
    context: RenderContext,
    scene: UiSceneSnapshot
  ): EditorPaneRenderPlan =
    val layoutContract  = scene.editorContract
    val workspaceLayout = layoutContract.workspace
    val snapshots =
      state.persisted.layout.editorPanes.flatMap {
        case (paneId, pane) =>
          for
            paneLayout <- workspaceLayout.paneLayouts.get(paneId)
            bufferId   <- pane.bufferId
            buffer     <- state.persisted.buffers.get(bufferId)
          yield paneId -> scene
            .textSnapshot(paneId)
            .getOrElse(
              snapshotForBuffer(buffer, paneLayout.contentRect, state, context)
            )
      }

    val columnSnapshots =
      state.persisted.layout.editorPanes.keys.iterator
        .map(paneId => paneId -> scene.columnSnapshotsFor(paneId))
        .filter(_._2.nonEmpty)
        .toMap

    EditorPaneRenderPlan(
      workspaceLayout,
      layoutContract,
      snapshots,
      columnSnapshots,
      annotationsFor(state, context, snapshots, columnSnapshots),
      scene.paneScrolls.view.mapValues(_.extent).toMap
    )

  /** What each visible buffer line carries -- comments, diagnostics, semantic tokens, ghosts -- as of `state`. Read per
    * frame rather than kept with the prepared scene: the scene is reused for as long as the layout is unchanged, and a
    * diagnostic arriving without moving a single line (spell check finishing, or being switched off, while a command
    * runner covers the editor) changes none of the things that decide that.
    */
  def annotationsFor(
    state: AppState,
    context: RenderContext,
    snapshots: Map[PaneId, TextLayoutSnapshot],
    columnSnapshots: Map[PaneId, Vector[ColumnSnapshotPlacement]]
  ): Map[BufferId, BufferRenderAnnotations] =
    val inputs = AnnotationInputs(
      snapshots,
      columnSnapshots,
      state.persisted.layout.editorPanes,
      state.persisted.buffers,
      state.runtime.bufferIndexMemos,
      state.runtime.languageService,
      state.runtime.wordInProgress,
      java.lang.Boolean.valueOf(state.runtime.chapterGhostsVisible),
      state.runtime.notesPane,
      java.lang.Boolean.valueOf(state.runtime.keywordHighlightsVisible),
      java.lang.Boolean.valueOf(state.runtime.resolvedCommentsVisible),
      state.persisted.config.markdownViewMode
    )
    context.caches.frameState.annotationsFor(context.surface, inputs)(
      visibleAnnotations(state, context, snapshots, columnSnapshots)
    )

  private def visibleAnnotations(
    state: AppState,
    context: RenderContext,
    snapshots: Map[PaneId, TextLayoutSnapshot],
    columnSnapshots: Map[PaneId, Vector[ColumnSnapshotPlacement]]
  ): Map[BufferId, BufferRenderAnnotations] =
    def shownSnapshots(bufferId: BufferId): List[TextLayoutSnapshot] =
      state.persisted.layout.editorPanes.toList.flatMap { (paneId, pane) =>
        if !pane.bufferId.contains(bufferId) then Nil
        else
          snapshots
            .get(paneId)
            .toList
            .flatMap(snapshot => snapshot :: columnSnapshots.getOrElse(paneId, Vector.empty).map(_.snapshot).toList)
      }

    val annotations = state.persisted.layout.editorPanes.values
      .flatMap(_.bufferId)
      .toList
      .distinct
      .flatMap { bufferId =>
        state.persisted.buffers.get(bufferId).map { buffer =>
          val index = state.annotationIndex(bufferId).getOrElse(AnnotationLineIndex.from(Nil, LineDiagnostics.empty))
          val terms = KeywordHighlights.paintedTerms(state, bufferId)
          val showResolved = state.runtime.resolvedCommentsVisible
          // A buffer with nothing to place on its lines never needs to know which lines are shown.
          val onLines =
            if index.comments.isEmpty && index.lineDiagnostics.isEmpty && terms.isEmpty then LineAnnotations.Empty
            else
              val key = LineAnnotationsKey(
                shownSnapshots(bufferId),
                index,
                showResolved,
                terms,
                buffer.document.content
              )
              context.caches.frameState.lineAnnotationsFor(context.surface, bufferId, key) { (previous, held) =>
                val move = state.runtime.languageService.diagnosticsState.moveBetween(
                  state.runtime.bufferIndexMemos.uriFor(buffer),
                  previous.index.lineDiagnostics,
                  key.index.lineDiagnostics
                )
                LineAnnotationsCarry.annotationsCarried(previous, held, key, move)
              } {
                val visibleLines = key.shown.iterator.flatMap(_.visualLines.iterator.map(_.bufferLine)).toSet
                LineAnnotations(
                  shownComments(index.commentsByLine(visibleLines), showResolved),
                  index.diagnosticsOnLines(visibleLines),
                  KeywordHighlights.onLines(buffer.document.content, terms, visibleLines)
                )
              }
          val semanticTokensAvailability =
            state.semanticTokensAvailability(bufferId).getOrElse(SemanticTokensAvailability.Pending)
          val ghostsByLine =
            if state.runtime.chapterGhostsVisible then
              context.caches.chapterGhosts.ghostsFor(buffer, state.persisted.buffers)
            else Map.empty[Int, String]
          bufferId -> BufferRenderAnnotations(
            onLines.commentsByLine,
            SpellChecker.withoutWordInProgress(state, bufferId, onLines.diagnosticsByLine),
            semanticTokensAvailability,
            ghostsByLine,
            onLines.keywordsByLine
          )
        }
      }
      .toMap
    annotations

  private def shownComments(
    byLine: Map[Int, List[DocumentComment]],
    showResolved: Boolean
  ): Map[Int, List[DocumentComment]] =
    if showResolved then byLine
    else byLine.view.mapValues(_.filterNot(_.resolved)).filter((_, comments) => comments.nonEmpty).toMap

  def visibleAnnotationLines[A](
    visibleLines: Set[Int],
    indexed: Map[Int, List[A]]
  ): Map[Int, List[A]] =
    visibleLines.iterator.flatMap(line => indexed.get(line).map(line -> _)).toMap

  /** Whether buffer text should actually be painted through the measured pixel-run path.
    *
    * `snapshot.usesMeasuredLayout` is a font-only judgement (proportional advances, ligatures, ...) computed once when
    * the pane's [[TextLayoutSnapshot]] is built -- including by [[com.serenity.state.manager.AuthoritativeUiScene]],
    * which has no surface to ask and always uses it as a scene-wide, surface-agnostic cache shared with mouse
    * targeting. `drawRunPx` is a no-op on a surface that measures no text (a terminal), so painting must additionally
    * require the surface's own capability -- #1105.
    */
  def usesMeasuredDrawing(snapshot: TextLayoutSnapshot, context: RenderContext): Boolean =
    snapshot.usesMeasuredLayout && context.surface.text.measuresText

  def snapshotForBuffer(
    buffer: Buffer,
    contentRect: LayoutRect,
    state: AppState,
    context: RenderContext
  ): TextLayoutSnapshot =
    // #1105: a surface that measures no text (a terminal) can't draw a measured pixel run at all -- drawRunPx
    // is a no-op there -- so a buffer that would otherwise pick a proportional text/ui font is forced onto the code
    // font instead, and the resulting snapshot is forced onto the cell path below, regardless of what the font itself
    // would have decided (ligatures, non-monospace advances, ...).
    val measuresText  = context.surface.text.measuresText
    val bufferFont    = if measuresText then context.fontForBuffer(buffer) else context.codeFont
    val panelWidthPx  = contentRect.width * context.cellMetrics.charWidth
    val panelHeightPx = contentRect.height * context.cellMetrics.lineHeight
    val bufferMetrics = TextLayoutSnapshot.cellMetricsOf(bufferFont, context.caches.wrappedLines.layoutMemos)
    val surfaceConfig = state.persisted.config.surfaceConfig
    // Column-based document layout (issue #1338): narrows the viewport (and so `baseViewport.visibleColumns`) to one
    // column's width whenever column mode and word wrap are both on -- otherwise this is exactly the three-argument
    // overload every pane used before, so off-path rendering is unaffected. Slice 4: the column width comes from the
    // count-driven `LayoutEngine.resolvedColumnCount`/`columnWidthCellsForCount` seam (via the `surfaceConfig`
    // overload), so a pinned `columnCount` narrows the same way Auto does.
    val baseViewport =
      LayoutEngine.updateBufferViewportDimensions(
        buffer,
        contentRect,
        surfaceConfig.wordWrapEnabled,
        columnModeEnabled = surfaceConfig.columnModeEnabled,
        surfaceConfig,
        ProseColumn.wrapCells(state)
      )
    val columnModeActive = surfaceConfig.columnModeEnabled && surfaceConfig.wordWrapEnabled
    val visibleColumns =
      // Column mode's `baseViewport.visibleColumns` is already the authoritative column width in cells (the same
      // value `CursorViewport.adjustForCursorColumnMode`'s snapping assumes) -- the measured-font overscan estimate
      // below answers a different question ("how many columns of this proportional font fit the whole pane") and
      // would disagree with it, so it is skipped entirely while a column is what is being wrapped/painted.
      if columnModeActive then baseViewport.visibleColumns
      else if bufferFont == context.codeFont then baseViewport.visibleColumns
      else
        visibleColumnsFor(
          bufferFont,
          context.caches.wrappedLines.layoutMemos,
          panelWidthPx,
          baseViewport.visibleColumns
        )
    val visibleLines = ScrollLimits.rowsThatFit(panelHeightPx, bufferMetrics.lineHeight)
    context.caches.scrollRows.report(
      buffer.id,
      ScrollRowCounts(
        baseViewport.visibleLines,
        CursorViewport.rowsThatFit(buffer, state, context.caches.wrappedLines.layoutMemos),
        visibleLines
      )
    )
    val sizedViewport = baseViewport.copy(
      visibleColumns = visibleColumns,
      visibleLines = visibleLines
    )
    val scrollViewport = baseViewport.copy(
      visibleLines = visibleLines
    )
    val leftColumn =
      if visibleColumns == baseViewport.visibleColumns then baseViewport.leftColumn
      else renderedLeftColumn(buffer, scrollViewport, surfaceConfig.wordWrapEnabled)
    val renderedViewport = sizedViewport.copy(
      leftColumn = leftColumn
    )
    val renderBuffer = buffer.copy(
      viewport = renderedViewport
    )
    context.surface.text.setFont(bufferFont)
    val cellMetricsForSnapshot = if measuresText then Some(bufferMetrics) else Some(context.cellMetrics)
    val proseScale             = com.serenity.ui.theme.RichTextStyling.proseZoom(bufferFont.sizePt)
    // A surface that measures text keeps deriving cell-based advances from the buffer's own font, same as
    // always. A surface with none (a terminal, #1105) has no real font metrics to derive from at all -- its own
    // declared `context.cellMetrics` (TUI's CellMetricsOne, 1 pixel == 1 terminal cell) is the only legitimate scale,
    // so this is what must reach the cell-based layout path instead of `TextLayoutSnapshot` re-deriving
    // an AWT measurement of a font this surface never actually draws (#1215).
    val snapshot =
      if columnModeActive then
        // Column-based document layout (issue #1338, Phase 1 rendering): wraps at the (narrower) column's own width
        // and paints only the active column's chunk of visual lines -- `renderedViewport.visibleColumns` is already
        // that column's full band in cells (from the column-aware `baseViewport` above). Slice 2: subtract the
        // per-column line-number rail from the wrap width so this single active-column snapshot matches the per-column
        // placements the scene builds (`AuthoritativeUiScene.forState`); zero when line numbers are off.
        val gutterWidthCells = LayoutEngine.perColumnGutterWidth(state)
        val columnTextWidthPx =
          math.max(1, (renderedViewport.visibleColumns - gutterWidthCells).max(1) * context.cellMetrics.charWidth)
        TextLayoutSnapshot.fromBufferColumn(
          renderBuffer,
          columnTextWidthPx,
          bufferFont,
          cellMetricsOverride = cellMetricsForSnapshot,
          forceCellLayout = !measuresText,
          proseScale = proseScale,
          dropCapsEnabled = state.persisted.config.documentConfig.dropCapsEnabled,
          wrapCache = context.caches.wrappedLines,
          tabSize = renderBuffer.effectiveIndentation(state.persisted.config.indentation).tabSize,
          headings = state.effectiveHeadingSettings,
          openings = renderBuffer.effectiveOpenings(state.persisted.config.openingsConfig),
          dropCapGapEm = state.persisted.config.documentConfig.dropCapGapEm,
          fallback = state.persisted.config.editorConfig.fontConfig.fallback
        )
      else
        TextLayoutSnapshot.fromBuffer(
          renderBuffer,
          panelWidthPx,
          bufferFont,
          wordWrapEnabled = surfaceConfig.wordWrapEnabled,
          cellMetricsOverride = cellMetricsForSnapshot,
          // #1215: forces the cell path during construction (not just the flag below) -- otherwise a "monospaced"
          // font whose measured-vs-cell auto-detection trips on this environment's own font-rendering quirks would
          // still bake real (and here, meaningless -- #1105) measured advances into the snapshot, discarding
          // `context.cellMetrics`.
          forceCellLayout = !measuresText,
          proseScale = proseScale,
          dropCapsEnabled = state.persisted.config.documentConfig.dropCapsEnabled,
          wrapCache = context.caches.wrappedLines,
          markdownViewMode = state.persisted.config.inlineMarkdownViewMode,
          tabSize = renderBuffer.effectiveIndentation(state.persisted.config.indentation).tabSize,
          headings = state.effectiveHeadingSettings,
          openings = renderBuffer.effectiveOpenings(state.persisted.config.openingsConfig),
          dropCapGapEm = state.persisted.config.documentConfig.dropCapGapEm,
          fallback = state.persisted.config.editorConfig.fontConfig.fallback,
          markdownLiveOnCells = state.persisted.config.documentConfig.markdownLiveInTerminal,
          paneHeightPx = Some(panelHeightPx)
        )
    if measuresText then snapshot else snapshot.copy(usesMeasuredLayout = false)

  private def visibleColumnsFor(font: FontSpec, memos: LayoutMemos, panelWidthPx: Int, gridVisibleColumns: Int): Int =
    val sample          = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
    val measuredAdvance = TextLayoutSnapshot.caretXsForText(sample, font, memos).lastOption.getOrElse(0.0f)
    val averageAdvance  = math.max(1.0f, measuredAdvance / sample.length.toFloat)
    val measuredColumns = math.ceil(panelWidthPx.toDouble / averageAdvance.toDouble).toInt + 32
    val gridOverscan    = gridVisibleColumns + 64

    math.max(gridOverscan, measuredColumns).max(1)

  private def renderedLeftColumn(buffer: Buffer, viewport: Viewport, wordWrapEnabled: Boolean): Int =
    if wordWrapEnabled then 0
    else
      val visibleColumns = math.max(1, viewport.visibleColumns)
      val cursor         = buffer.editing.cursorPositions.headOption.getOrElse(CursorPosition(viewport.topLine, 0))
      val cursorColumn   = cursor.column.max(0)
      val lineLength     = buffer.document.content.getLine(cursor.line).map(_.length).getOrElse(cursorColumn)
      val maxForCursor   = math.max(0, cursorColumn - visibleColumns + 1)
      val maxForLine     = math.max(0, lineLength - visibleColumns + 1)

      viewport.leftColumn.max(0).min(maxForCursor).min(maxForLine)

  /** Geometry for the panes drawn by [[RendererPaneContent.renderPlainBufferContent]]: which buffer line each visual
    * row shows (to translate `Damage`'s buffer-line facts into row indices) and the pixel band each row owns (to know
    * what a preserved row's pixels actually cover).
    *
    * Panes on any other path — the welcome text, the empty-pane filler, the inline markdown lens, which paint over the
    * whole content rect from inputs this record does not track — are left out, so they always redraw in full.
    */
  def paneRecordsFor(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan
  ): Map[PaneId, PaneFrameRecord] =
    state.persisted.layout.editorPanes.flatMap {
      case (paneId, pane) =>
        for
          paneLayout <- renderPlan.paneLayouts.get(paneId)
          bufferId   <- pane.bufferId
          buffer     <- state.persisted.buffers.get(bufferId)
          snapshot   <- renderPlan.snapshots.get(paneId)
          if buffer.document.content.weight > 0
          columns = renderPlan.columnSnapshotsFor(paneId)
        yield paneId -> ColumnPaneRows
          .flatSnapshot(columns)
          .fold(
            paneFrameRecord(bufferId, paneLayout.contentRect, context, snapshot).copy(rowOverlays =
              RowOverlays.of(
                RendererChapterGhosts.rowGhosts(
                  snapshot,
                  renderPlan.annotations.get(bufferId).map(_.ghostsByLine).getOrElse(Map.empty)
                ),
                RendererCursorReadout.placement(state, context, paneId, paneLayout.contentRect, snapshot)
              )
            )
          )(
            columnFrameRecord(bufferId, paneLayout.contentRect, context, columns, _)
          )
    }.toMap

  private def columnFrameRecord(
    bufferId: BufferId,
    contentRect: LayoutRect,
    context: RenderContext,
    columns: Vector[ColumnSnapshotPlacement],
    pageSnapshot: TextLayoutSnapshot
  ): PaneFrameRecord =
    val records = columns.map { column =>
      val columnRect = TextGeometry.columnRect(contentRect, column)
      val record     = paneFrameRecord(bufferId, columnRect, context, column.snapshot)
      record.copy(rowRects = withLastRowToColumnBottom(record.rowRects, columnRect, context, column.snapshot))
    }
    PaneFrameRecord(
      bufferId = bufferId,
      rowBufferLines = records.flatMap(_.rowBufferLines),
      rowRects = records.flatMap(_.rowRects),
      overflowingRows = records
        .zip(ColumnPaneRows.firstRows(columns))
        .flatMap((record, first) => record.overflowingRows.map(_ + first))
        .toSet,
      snapshot = pageSnapshot
    )

  /** A column holds the rows that fit its height, so what lies below its last row is blank room that rows used to fill
    * when the column broke later. The last row owns it, and so repaints it, when the column changes.
    */
  private def withLastRowToColumnBottom(
    rowRects: Vector[PixelRect],
    columnRect: LayoutRect,
    context: RenderContext,
    snapshot: TextLayoutSnapshot
  ): Vector[PixelRect] =
    val bottomPx = RendererPaneContent.textRowMetrics(columnRect, context, snapshot).contentBottomPx
    rowRects.lastOption.fold(rowRects) { last =>
      rowRects.updated(rowRects.length - 1, last.copy(heightPx = math.max(last.heightPx, bottomPx - last.yPx)))
    }

  private def paneFrameRecord(
    bufferId: BufferId,
    contentRect: LayoutRect,
    context: RenderContext,
    snapshot: TextLayoutSnapshot
  ): PaneFrameRecord =
    PaneFrameRecord(
      bufferId = bufferId,
      rowBufferLines = snapshot.visualLines.map(_.bufferLine),
      rowRects = paneRowRects(contentRect, context, snapshot),
      overflowingRows = overflowingRows(contentRect, context, snapshot),
      snapshot = snapshot
    )

  /** Rows whose run reaches past the pane's content rect.
    *
    * Unwrapped layout shapes a couple of columns of overscan and glyphs are clipped to the whole surface rather than to
    * the pane, so such a row paints pixels outside the band that could be preserved for it. Those rows are always
    * redrawn rather than reasoned about.
    */
  private[renderer] def overflowingRows(
    contentRect: LayoutRect,
    context: RenderContext,
    snapshot: TextLayoutSnapshot
  ): Set[Int] =
    val contentWidthPx = (contentRect.right - contentRect.x) * context.cellMetrics.charWidth
    snapshot.visualLines.zipWithIndex.collect {
      case (visualLine, row) if visualLine.xOffsetPx + visualLine.widthPx > contentWidthPx.toFloat => row
    }.toSet

  /** The pixel band each of `snapshot`'s visible rows owns within `contentRect`, clamped to it -- the pane's own text,
    * or a line-number column painted row for row against the same snapshot.
    */
  private[renderer] def paneRowRects(
    contentRect: LayoutRect,
    context: RenderContext,
    snapshot: TextLayoutSnapshot
  ): Vector[PixelRect] =
    snapshot.visualLines.indices.toVector.map(rowRectIn(contentRect, context, snapshot))

  /** The last of [[paneRowRects]], read without building the rest. */
  private[renderer] def lastPaneRowRect(
    contentRect: LayoutRect,
    context: RenderContext,
    snapshot: TextLayoutSnapshot
  ): Option[PixelRect] =
    Option.when(snapshot.visualLines.nonEmpty)(
      rowRectIn(contentRect, context, snapshot)(snapshot.visualLines.length - 1)
    )

  private[renderer] def rowRectIn(
    contentRect: LayoutRect,
    context: RenderContext,
    snapshot: TextLayoutSnapshot
  ): Int => PixelRect =
    val rowMetrics    = RendererPaneContent.textRowMetrics(contentRect, context, snapshot)
    val leftPx        = context.cellMetrics.toPixelX(contentRect.x)
    val widthPx       = context.cellMetrics.toPixelX(contentRect.right) - leftPx
    val topLimitPx    = context.cellMetrics.toPixelY(contentRect.y)
    val bottomLimitPx = rowMetrics.contentBottomPx
    row =>
      val topPx    = rowMetrics.bandTopPx(row).max(topLimitPx)
      val bottomPx = rowMetrics.bandBottomPx(row).min(bottomLimitPx)
      PixelRect(leftPx, topPx, widthPx.max(0), (bottomPx - topPx).max(0))
