package com.serenity.ui.layout

import com.serenity.state.models.{AppState, SurfaceContent}

/** A hover's text in rows as tall as a menu's, where text is measured. On a cell grid it is laid out as any panel of
  * plain rows is.
  */
private[ui] object QuickInfoComposition:

  def frameHeightFor(info: SurfaceContent.QuickInfo, state: AppState): Int =
    UiRowHeight.of(state).fold(math.max(3, rowsOf(info) + FrameCells))(_.cellsForRows(RowCount(rowsOf(info))))

  def forState(
    info: SurfaceContent.QuickInfo,
    frameRect: LayoutRect,
    state: AppState
  ): Option[ResolvedSurfaceComposition] =
    UiRowHeight.of(state).map { row =>
      val rows     = row.rowsIn(frameRect.height).min(rowsOf(info))
      val frame    = frameRect.copy(height = rows + FrameCells)
      val resolved = SurfaceContentResolver.resolve(info, frame, SurfaceRenderMode.Floating)
      row.placed(RowsSurfaceComposition.forResolved(resolved, frame).copy(builtByRowsAdapter = false), frameRect, rows)
    }

  private val FrameCells: Int = 2 * SurfaceFrameLayout.DefaultBorderCells

  private def rowsOf(info: SurfaceContent.QuickInfo): Int = info.text.linesIterator.size.max(1)
