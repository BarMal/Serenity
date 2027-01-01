package com.serenity.state.manager

import com.serenity.keystroke.events.*
import com.serenity.state.models.*
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*

/** Pure pixel/cell geometry shared by every mouse hit-testing module: mapping a mouse event's column/row (and, when
  * available, its precise pixel position) onto floating-surface frames and their item rows. Holds no state and calls
  * back into no capability, so every hit-testing module can depend on it without widening its own port.
  */
private[manager] object MouseHitTestGeometry:

  def floatingCellMetrics(state: AppState): CellMetrics =
    TextLayoutSnapshot.cellMetricsOf(
      FontLoader.previewCodeSpec(state.persisted.config.editorConfig.fontConfig),
      state.runtime.anchorWraps.lines.layoutMemos
    )

  /** The grid the shared scene is laid out on (`AuthoritativeUiScene.forState`): a terminal's cell, else the code
    * font's.
    */
  def sceneCellMetrics(state: AppState): CellMetrics =
    if state.runtime.capabilities.isCellGrid then CellMetrics.cellUnit else floatingCellMetrics(state)

  /** Where `event` is on that grid, the middle of its pixel where the window says which, else of its cell. */
  def sceneCell(event: MouseInputEvent, state: AppState): (Double, Double) =
    val metrics = sceneCellMetrics(state)
    (
      event.pixelX.fold(event.col + 0.5)(px => (px + 0.5) / metrics.charWidth),
      event.pixelY.fold(event.row + 0.5)(px => (px + 0.5) / metrics.lineHeight)
    )

  /** `visibleFloatingSurfaces`, not `floatingSurfaces`: the cursor info bar is derived per frame rather than stored,
    * and it floats over the document right where the caret is -- so reading the stored list alone let every click on
    * the bar fall through to the hidden text it was covering (#1292).
    */
  def isInsideFloatingSurface(
    event: MouseInputEvent,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Boolean =
    state.runtime.viewportSize.exists { viewportSize =>
      state.visibleFloatingSurfaces.exists(insideFloatingSurface(event, state, viewportSize, _, authoritativeScene))
    }

  /** Whether `event` lands inside a single floating surface's frame -- the per-surface primitive
    * [[isInsideFloatingSurface]] applies across every floating surface, and that a caller with one specific surface
    * already in hand (e.g. the comment lens) can use directly instead of re-deriving it from `state.floatingSurfaces`.
    */
  def insideFloatingSurface(
    event: MouseInputEvent,
    state: AppState,
    viewportSize: ViewportSize,
    surface: UiSurface,
    authoritativeScene: AuthoritativeUiScene
  ): Boolean =
    val scene    = authoritativeScene.forState(state, viewportSize)
    val layout   = scene.calculatedLayout
    val contract = scene.editorContract
    val metrics  = floatingCellMetrics(state)
    contract.overlayRect(surface.id).exists { rect =>
      val geometry = FloatingSurfaceGeometry
        .fromCells(
          rect,
          metrics,
          borderCells = 0,
          itemCount = 0,
          hasHeader = false,
          hasFooter = false,
          itemGapRows = 0.0
        )
        .translated(
          0.0,
          FloatingSurfaceGeometry.signedRowOffsetPixels(
            layout.floatingOverlayOffsetRows.getOrElse(surface.id, 0.0),
            metrics
          )
        )
      (event.pixelX, event.pixelY) match
        case (Some(pixelX), Some(pixelY)) => geometry.frame.contains(pixelX, pixelY)
        case _                            => rect.contains(event.col, event.row)
    }

  def overlayDisplayedRowIndexAt(
    event: MouseInputEvent,
    contentRect: LayoutRect,
    rowSlots: List[SurfaceContentRowSlot],
    itemTargetRows: Int = 1
  ): Option[Int] =
    val insideColumns = event.col >= contentRect.x && event.col < contentRect.right
    Option
      .when(insideColumns)(())
      .flatMap(_ =>
        rowSlots.collectFirst {
          case SurfaceContentRowSlot(SurfaceContentRowKind.Item(index), y)
              if event.row >= y && event.row < y + math.max(1, itemTargetRows) =>
            index
        }
      )
