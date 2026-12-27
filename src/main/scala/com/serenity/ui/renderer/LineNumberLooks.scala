package com.serenity.ui.renderer

import com.serenity.lsp.model.Diagnostic
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme

/** What one row of a line-number counter shows: its label (the number, or a wrapped row's continuation mark), where the
  * label sits, the band its background fills (down to the next row's, or the counter's foot), and the diagnostics
  * marked beside it. Two rows that look alike paint the same pixels.
  */
final case class LineNumberLook(
    label: String,
    band: PixelRect,
    rowY: Int,
    topPx: Int,
    heightPx: Int,
    ascentPx: Int,
    diagnostics: List[Diagnostic]
)

/** What every counter row is painted with. A change to any of it changes a row's pixels while its look stays the same,
  * so it repaints every number.
  */
final case class LineNumberStyle(
    theme: Theme,
    fonts: List[FontSpec],
    metrics: List[CellMetrics],
    insetPx: Double,
    wordWrap: Boolean,
    counters: Map[PaneId, List[LayoutRect]]
)

/** The looks of the counter rows a frame paints, per pane and per counter (left, then right), and the style they were
  * painted in: what a surface holds of its line numbers, to tell which of them a frame needs to paint again.
  */
final case class LineNumberLooks(style: LineNumberStyle, panes: Map[PaneId, List[Map[Int, LineNumberLook]]]):

  /** The rows of `paneId` whose look differs from `before`'s at the same row, or `None` when that cannot be told:
    * nothing is known of what the surface holds, the style changed, or the pane shows no rows to compare.
    */
  def changedRows(before: Option[LineNumberLooks], paneId: PaneId): Option[Set[Int]] =
    for
      previous <- before.filter(_.style == style)
      was      <- previous.panes.get(paneId)
      now      <- panes.get(paneId)
      if was.length == now.length
    yield was
      .zip(now)
      .flatMap((before, after) => (before.keySet ++ after.keySet).filter(row => before.get(row) != after.get(row)))
      .toSet

object LineNumberLooks:

  private val ContinuationLabel = "\u21aa"

  def of(state: AppState, context: RenderContext, renderPlan: EditorPaneRenderPlan): LineNumberLooks =
    val wordWrap = state.persisted.config.surfaceConfig.wordWrapEnabled
    val counters = renderPlan.layoutContract.panesInOrder.map { (paneId, pane) =>
      paneId -> (pane.lineNumberRect.toList ++ pane.rightLineNumberRect.toList)
    }.toMap
    val style = LineNumberStyle(
      state.persisted.theme,
      List(context.uiFont, context.textFont, context.codeFont),
      List(context.cellMetrics, context.uiMetrics),
      SurfaceTextInset.px(state.persisted.config),
      wordWrap,
      counters
    )
    val panes = renderPlan.layoutContract.panesInOrder.flatMap { (paneId, pane) =>
      for
        snapshot <- renderPlan.snapshots.get(paneId)
        layout   <- renderPlan.paneLayouts.get(paneId)
      yield
        val diagnostics = state.persisted.layout.editorPanes
          .get(paneId)
          .flatMap(_.bufferId)
          .flatMap(renderPlan.annotations.get)
          .fold(Map.empty[Int, List[Diagnostic]])(_.diagnosticsByLine)
        val rowCount = snapshot.visualLines.length
        val sides = pane.lineNumberRect.toList.map(rect => rect -> layout.lineNumberRowSlots(rowCount)) ++
          pane.rightLineNumberRect.toList.map(rect => rect -> layout.rightLineNumberRowSlots(rowCount))
        paneId -> sides.map((rect, slots) =>
          val bands = RendererGutter.counterRowBands(state, context, paneId, snapshot, rect)
          rowLooks(context, snapshot, rect, slots, bands, diagnostics, wordWrap)
        )
    }.toMap
    LineNumberLooks(style, panes)

  private def rowLooks(
    context: RenderContext,
    snapshot: TextLayoutSnapshot,
    counter: LayoutRect,
    slots: List[SurfaceContentRowSlot],
    bands: Vector[PixelRect],
    diagnostics: Map[Int, List[Diagnostic]],
    wordWrap: Boolean
  ): Map[Int, LineNumberLook] =
    val rowMetrics = RendererPaneContent.textRowMetrics(counter, context, snapshot)
    slots.flatMap {
      case SurfaceContentRowSlot(SurfaceContentRowKind.Item(index), rowY) if rowMetrics.lineFits(index) =>
        snapshot.visualLines.lift(index).map { visualLine =>
          val numbered = !wordWrap || visualLine.startColumn == 0
          index -> LineNumberLook(
            if numbered then (visualLine.bufferLine + 1).toString else ContinuationLabel,
            bands.lift(index).getOrElse(PixelRect(0, 0, 0, 0)),
            rowY + rowMetrics.blankRowsAbove(index),
            rowMetrics.lineTopPx(index),
            snapshot.lineHeightPx,
            snapshot.ascentPx,
            if numbered then diagnostics.getOrElse(visualLine.bufferLine, Nil) else Nil
          )
        }
      case _ => None
    }.toMap
