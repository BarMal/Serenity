package com.serenity.ui.layout

import com.serenity.state.models.*
import com.serenity.ui.fonts.FontLoader

/** How tall the rows of a menu or a dialog are, how far apart its items and how far inside its frame they all are, in
  * whole pixels, on a grid of rows `gridPx` tall.
  */
final private[layout] case class UiRowHeight(px: Int, gapPx: Int, paddingPx: Int, gridPx: Int):

  def inCells(pixels: Int): Double = pixels.toDouble / gridPx

  /** A frame round `chrome` rows and `items` rows, with a gap between two items and nowhere else. */
  def frameHeightPx(chrome: Int, items: Int): Int =
    2 * paddingPx + (chrome + items) * px + (items - 1).max(0) * gapPx

  def cellsFor(pixels: Int): Int = (pixels + gridPx - 1) / gridPx

  /** The items that fit a frame `heightPx` tall beside `chrome` rows. */
  def itemsIn(heightPx: Int, chrome: Int): Int =
    (heightPx - 2 * paddingPx - chrome * px + gapPx).max(0) / (px + gapPx)

  /** The cells a frame round `rows` of these, one right under another, takes. */
  def cellsForRows(rows: Int): Int = cellsFor(frameHeightPx(chrome = rows, items = 0))

  /** `plan`, laid out a cell to a row in a frame at `frameRect`'s top, in rows of this height instead, in a frame as
    * tall as its `rows` of them.
    */
  def placed(plan: ResolvedSurfaceComposition, frameRect: LayoutRect, rows: Int): ResolvedSurfaceComposition =
    val firstRow = frameRect.y + SurfaceFrameLayout.DefaultBorderCells
    def moved(rect: LogicalPixelRect): LogicalPixelRect =
      rect.copy(
        y = frameRect.y + (paddingPx + (rect.y - firstRow) * px) / gridPx,
        height = rect.height * px / gridPx
      )
    plan.copy(
      bounds = moved(plan.bounds),
      paintBoxes = plan.paintBoxes.map(box => box.copy(rect = moved(box.rect))),
      hitRegions = plan.hitRegions.map(hit => hit.copy(rect = moved(hit.rect))),
      frame = Some(
        LogicalPixelRect(
          frameRect.x,
          frameRect.y,
          frameRect.width,
          inCells(frameHeightPx(chrome = rows, items = 0))
        )
      )
    )

  /** How many rows a frame `cells` tall has room for. */
  def rowsIn(cells: Int): Int = ((cells * gridPx - 2 * paddingPx) / px).max(0)

  /** How far down the cells it is placed in each menu of `state`'s chain starts, for a submenu's first row to be level
    * with the row that opened it. The first menu starts at the top of its cells.
    */
  def topPx(menu: ContextMenu, state: AppState): Int =
    val chain = ContextMenuChain.of(state)
    val depth = chain.indexWhere(_._2 == menu)
    chain.slice(1, depth + 1).foldLeft(0) {
      case (top, (surface, _)) =>
        surface.presentation match
          case SurfacePresentation.Floating(_, SurfacePlacement.BesideRow(row)) =>
            Math.floorMod(top + row * (px + gapPx), gridPx)
          case _ => 0
    }

private[layout] object UiRowHeight:

  /** None on a cell grid, or where nothing measures text. Items are apart only where the config says so
    * (`ui.command_runner.item_gap_rows`), by as many pixels as those rows of the grid are.
    */
  def of(state: AppState): Option[UiRowHeight] =
    val config = state.persisted.config
    val fonts  = config.editorConfig.fontConfig
    val memos  = state.runtime.anchorWraps.lines.layoutMemos
    Option.when(!state.runtime.capabilities.isCellGrid && memos.measurer.isDefined) {
      val grid   = TextLayoutSnapshot.cellMetricsOf(FontLoader.previewCodeSpec(fonts), memos)
      val gridPx = grid.lineHeight
      UiRowHeight(
        px = memos.uiRows.heightPx(FontLoader.previewUiSpec(fonts), config.interfaceDensity, gridPx),
        gapPx = math.round(config.surfaceConfig.commandRunnerItemGapRows.fold(0.0)(_.max(0.0)) * gridPx).toInt,
        paddingPx = SurfaceFrameLayout.DefaultBorderCells * grid.charWidth,
        gridPx = gridPx
      )
    }
