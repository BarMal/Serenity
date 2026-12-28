package com.serenity.state.manager

import scala.annotation.tailrec

import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.FontSpec

/** Lays out a whole [[AppState]] into the [[UiSceneSnapshot]] that rendering and mouse targeting share. Pure apart from
  * the shared [[WrappedLineCache]], so [[AuthoritativeUiScene]] can run it without holding any lock.
  */
private[serenity] object UiSceneBuilder:

  type Build = (AppState, ViewportSize, FontSpec, FontSpec, Option[CellMetrics]) => UiSceneSnapshot

  def apply(wrappedLines: WrappedLineCache, counting: ScrollCounting = ScrollCounting.Inline): Build =
    (state, viewportSize, codeFont, textFont, cellMetrics) =>
      build(wrappedLines, counting, state, viewportSize, codeFont, textFont, cellMetrics)

  private def build(
    wrappedLines: WrappedLineCache,
    counting: ScrollCounting,
    state: AppState,
    viewportSize: ViewportSize,
    codeFont: FontSpec,
    textFont: FontSpec,
    cellMetrics: Option[CellMetrics]
  ): UiSceneSnapshot =
    val layout           = LayoutEngine.calculateLayoutWithUI(state, viewportSize)
    val base             = UiSceneSnapshot.from(state, layout, viewportSize)
    val surfaceConfig    = state.persisted.config.surfaceConfig
    val columnModeActive = surfaceConfig.columnModeEnabled && surfaceConfig.wordWrapEnabled
    val perPane = base.paneLayouts.flatMap {
      case (paneId, paneLayout) =>
        for
          pane     <- state.persisted.layout.editorPanes.get(paneId)
          bufferId <- pane.bufferId
          buffer   <- state.persisted.buffers.get(bufferId)
        yield
          val laidOut = PaneTextLayout.build(
            state,
            buffer,
            paneLayout.contentRect,
            codeFont,
            textFont,
            cellMetrics,
            wrappedLines
          )
          val scroll =
            Option.when(!columnModeActive && ScrollbarLayout.hasBar(state, paneLayout))(
              ScrollKey(laidOut.widthPx, buffer.document.contentVersion) -> paneScroll(
                state,
                buffer,
                laidOut.viewport,
                laidOut.snapshot,
                laidOut.widthPx,
                laidOut.font,
                laidOut.fontMetrics,
                laidOut.forceCellLayout,
                paneLayout.contentRect.height * laidOut.gridMetrics.lineHeight,
                wrappedLines,
                counting
              )
            )
          paneId -> (laidOut.snapshot, laidOut.columns, scroll)
    }
    val textSnapshots   = perPane.view.mapValues(_._1).toMap
    val columnSnapshots = perPane.view.mapValues(_._2).filter(_._2.nonEmpty).toMap
    val scrolls         = perPane.flatMap((paneId, parts) => parts._3.map(paneId -> _))
    val paneScrolls = scrolls.flatMap {
      case (paneId, (_, Right(scroll))) => Some(paneId -> scroll)
      case (paneId, (key, Left(_)))     => counting.shownWhile(paneId, key).map(paneId -> _)
    }
    val pendingScrolls = scrolls.flatMap((paneId, scroll) => scroll._2.left.toOption.map(paneId -> _))
    base
      .withTextSnapshots(textSnapshots)
      .withColumnSnapshots(columnSnapshots)
      .withPaneScrolls(paneScrolls)
      .withPendingScrolls(pendingScrolls)
      .withScrollKeys(scrolls.map((paneId, scroll) => paneId -> scroll._1))

  /** Counted as the wrap that laid the pane's rows out, so the bar's rows and the viewport's agree. The lines the
    * snapshot has just drawn whole are counted from it rather than wrapped a second time, which keeps an edit's cost to
    * the bar at the edit's own line. With word wrap the bar measures the pixels those rows paint to (#1917), so a
    * screen of headings is as long on the bar as on screen.
    */
  private def paneScroll(
    state: AppState,
    buffer: Buffer,
    viewport: Viewport,
    drawn: TextLayoutSnapshot,
    widthPx: Int,
    font: FontSpec,
    fontMetrics: CellMetrics,
    forceCellLayout: Boolean,
    paneHeightPx: Int,
    wrappedLines: WrappedLineCache,
    counting: ScrollCounting
  ): Either[PendingScroll, PaneScroll] =
    val config        = state.persisted.config
    val surfaceConfig = config.surfaceConfig
    val pending =
      if !surfaceConfig.wordWrapEnabled then
        PendingScroll(
          VisualRowCounts.oneRowPerLine(buffer.document.content.lineCount),
          viewport.topLine,
          viewport.topVisualLine,
          viewport.visibleLines,
          ShownLines.drawnBy(drawn, viewport.topLine)
        )
      else
        val wholeLines = wholeLinesDrawn(drawn)
        val tabSize    = buffer.effectiveIndentation(config.indentation).tabSize
        val headings   = state.effectiveHeadingSettings
        val openings   = buffer.effectiveOpenings(config.openingsConfig)
        val fallback   = config.editorConfig.fontConfig.fallback
        val rows = VisualRowCounts.forBuffer(
          buffer,
          widthPx,
          font,
          Some(fontMetrics),
          forceCellLayout,
          wrappedLines,
          config.documentConfig.dropCapsEnabled,
          config.inlineMarkdownViewMode,
          tabSize,
          known = wholeLines.get,
          painted = wholeLines,
          headings = headings,
          openings = openings,
          dropCapGapEm = config.documentConfig.dropCapGapEm,
          fallback = fallback,
          markdownLiveOnCells = config.documentConfig.markdownLiveInTerminal
        )
        val richText = RichTextContext.forBuffer(
          buffer,
          font,
          config.documentConfig.dropCapsEnabled,
          config.inlineMarkdownViewMode,
          forceCellLayout,
          wrappedLines,
          tabSize,
          headings,
          openings,
          config.documentConfig.dropCapGapEm,
          fallback,
          config.documentConfig.markdownLiveInTerminal
        )
        val heights =
          PaneHeights.forBuffer(buffer, widthPx, font, Some(fontMetrics), forceCellLayout, richText, wrappedLines, rows)
        PendingScroll(
          heights.linePx,
          viewport.topLine,
          viewport.topVisualLine,
          paneHeightPx,
          ShownLines.drawnBy(drawn, viewport.topLine),
          heights.placement
        )
    if counting.isDeferred then pending.counted.toRight(pending)
    else
      Right(
        PaneScroll.of(
          pending.rows,
          pending.topLine,
          pending.topVisualLine,
          pending.visibleRows,
          pending.shownLines,
          pending.placement
        )
      )

  /** The rows of each line `snapshot` draws from its first row to its last: not the first when the view starts part-way
    * through it, nor the last, which the snapshot may have cut short.
    */
  private def wholeLinesDrawn(snapshot: TextLayoutSnapshot): Map[Int, Int] =
    val drawn = snapshot.visualLines
    @tailrec
    def from(first: Int, whole: Map[Int, Int]): Map[Int, Int] =
      drawn.lift(first) match
        case None => whole
        case Some(row) =>
          val next = drawn.indexWhere(_.bufferLine != row.bufferLine, first)
          if next < 0 then whole
          else from(next, if row.startColumn == 0 then whole.updated(row.bufferLine, next - first) else whole)
    from(0, Map.empty)
