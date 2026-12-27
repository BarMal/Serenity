package com.serenity.ui.renderer

import com.serenity.lsp.model.Diagnostic
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme

/** What one row of a line-number counter shows: its label (the number, or a wrapped row's continuation mark), where the
  * label sits, the band its background fills (down to the next row's, or the counter's foot), and the marker beside it
  * (whether there is one, and the worst severity it is coloured by). Two rows that look alike paint the same pixels.
  */
final case class LineNumberLook(
    label: String,
    band: PixelRect,
    rowY: Int,
    topPx: Int,
    heightPx: Int,
    ascentPx: Int,
    marker: Option[Option[Int]]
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

/** Counter row looks, per pane and per counter (left, then right), and the style they were painted in: what a surface
  * holds of its line numbers, to tell which of them a frame needs to paint again. A row maps to its look, or to `None`
  * where it shows no label; a row missing from the map is one nothing is known about, and compares as changed.
  */
final case class LineNumberLooks(style: LineNumberStyle, panes: Map[PaneId, List[Map[Int, Option[LineNumberLook]]]]):

  /** The rows of `paneId` this frame looked at whose look differs from what `before` holds for them, or `None` when
    * nothing can be compared: nothing is known of the surface, or the style changed.
    */
  def changedRows(before: Option[LineNumberLooks], paneId: PaneId): Option[Set[Int]] =
    for
      previous <- before.filter(_.style == style)
      now      <- panes.get(paneId)
    yield
      val was = previous.panes.get(paneId).filter(_.length == now.length).getOrElse(now.map(_ => Map.empty))
      was
        .zip(now)
        .flatMap((held, seen) => seen.collect { case (row, look) if !held.get(row).contains(look) => row })
        .toSet

  /** What the surface holds once this frame is painted: `before`'s looks updated with this frame's. A pane whose rows
    * moved (`moved`) keeps only this frame's, as the rows it held are no longer where they were.
    */
  def over(before: Option[LineNumberLooks], moved: Set[PaneId]): LineNumberLooks =
    before.filter(_.style == style).fold(this) { previous =>
      copy(panes = panes.map { (paneId, now) =>
        val held = previous.panes.get(paneId).filter(was => was.length == now.length && !moved.contains(paneId))
        paneId -> held.fold(now)(_.zip(now).map(_ ++ _))
      })
    }

object LineNumberLooks:

  private val ContinuationLabel = "\u21aa"

  /** The looks of each pane's `rows`, the rows the frame may repaint. */
  def of(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    rows: Map[PaneId, Set[Int]]
  ): LineNumberLooks =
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
        wanted   <- rows.get(paneId)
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
        paneId -> sides.map { (rect, slots) =>
          val looked = if wanted.isEmpty then Nil else slots
          rowLooks(state, context, paneId, snapshot, rect, looked, wanted, diagnostics, wordWrap)
        }
    }.toMap
    LineNumberLooks(style, panes)

  private def rowLooks(
    state: AppState,
    context: RenderContext,
    paneId: PaneId,
    snapshot: TextLayoutSnapshot,
    counter: LayoutRect,
    slots: List[SurfaceContentRowSlot],
    wanted: Set[Int],
    diagnostics: Map[Int, List[Diagnostic]],
    wordWrap: Boolean
  ): Map[Int, Option[LineNumberLook]] =
    lazy val rowMetrics = RendererPaneContent.textRowMetrics(counter, context, snapshot)
    lazy val bands      = RendererGutter.counterRowBands(state, context, paneId, snapshot, counter)
    val shown = slots.flatMap {
      case SurfaceContentRowSlot(SurfaceContentRowKind.Item(index), rowY)
          if wanted.contains(index) && rowMetrics.lineFits(index) =>
        snapshot.visualLines.lift(index).map { visualLine =>
          val numbered = !wordWrap || visualLine.startColumn == 0
          val marked   = if numbered then diagnostics.getOrElse(visualLine.bufferLine, Nil) else Nil
          index -> LineNumberLook(
            if numbered then (visualLine.bufferLine + 1).toString else ContinuationLabel,
            bands.lift(index).getOrElse(PixelRect(0, 0, 0, 0)),
            rowY + rowMetrics.blankRowsAbove(index),
            rowMetrics.lineTopPx(index),
            snapshot.lineHeightPx,
            snapshot.ascentPx,
            Option.when(marked.nonEmpty)(marked.flatMap(_.severity).map(_.code).minOption)
          )
        }
      case _ => None
    }.toMap
    if slots.isEmpty then Map.empty else wanted.iterator.map(row => row -> shown.get(row)).toMap
