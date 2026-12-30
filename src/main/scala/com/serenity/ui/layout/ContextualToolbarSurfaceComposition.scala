package com.serenity.ui.layout

import com.serenity.command.CommandOption
import com.serenity.state.models.*

/** Declarative composition plan for the contextual toolbar (issue #819, slice 1) -- the per-mode floating action bar
  * and its dropdown/input detail row -- resolved into one paint/hit-test plan, the same pattern
  * `ContextMenuSurfaceComposition` and `CommandRunnerSurfaceComposition` already establish for the other migrated
  * surfaces.
  *
  * Row *content* stays sourced from `ContextualToolbarContentResolver.resolve` -- the same, separately-tested row
  * builder the pre-migration renderer used -- so this object owns row *position* (via
  * `SurfaceFrameLayout.contentRowSlotsFor`, with no header/footer/keyhint slots, exactly mirroring how frame sizing
  * already computes it in `EditorLayoutContract`) and *hit-testing* only.
  *
  * Hit regions are built from `ContextualToolbarLayout`'s own public per-row geometry helpers
  * (`itemCellWidths`/`rowLeadingPadding`/`hasTrailingGroupSeparator` for top-level items, `detailRowGroups` for an open
  * dropdown) rather than re-deriving that geometry independently -- so a click can no longer land on a different item
  * than the one painted there.
  */
object ContextualToolbarSurfaceComposition:

  private val TopLevelPrefix    = "contextual-toolbar-item:"
  private val DropdownPrefix    = "contextual-toolbar-dropdown:"
  private val InputPrefix       = "contextual-toolbar-input:"
  private val DropdownSeparator = "\u0000"

  /** The stable focus id a `ContextualToolbarHit` addresses. */
  def focusId(hit: ContextualToolbarHit): SurfaceFocusId =
    hit match
      case ContextualToolbarHit.TopLevelItem(index) =>
        SurfaceFocusId(s"$TopLevelPrefix$index")
      case ContextualToolbarHit.DropdownOption(itemId, optionIndex) =>
        SurfaceFocusId(s"$DropdownPrefix$itemId$DropdownSeparator$optionIndex")
      case ContextualToolbarHit.InputDetail(itemId) =>
        SurfaceFocusId(s"$InputPrefix$itemId")

  /** Recovers the `ContextualToolbarHit` a `hitAt` hit's focus id addresses, the inverse of `focusId`. */
  def hitFromFocusId(id: SurfaceFocusId): Option[ContextualToolbarHit] =
    val value = id.value
    if value.startsWith(TopLevelPrefix) then
      value.stripPrefix(TopLevelPrefix).toIntOption.map(ContextualToolbarHit.TopLevelItem.apply)
    else if value.startsWith(DropdownPrefix) then
      value.stripPrefix(DropdownPrefix).split(DropdownSeparator, 2) match
        case Array(itemId, index) => index.toIntOption.map(ContextualToolbarHit.DropdownOption(itemId, _))
        case _                    => None
    else if value.startsWith(InputPrefix) then Some(ContextualToolbarHit.InputDetail(value.stripPrefix(InputPrefix)))
    else None

  def forToolbar(
    toolbarState: ContextualToolbarState,
    state: AppState,
    frameRect: LayoutRect
  ): ResolvedSurfaceComposition =
    val toolbarContent = SurfaceContent.ContextualToolbar(toolbarState)
    val borderCells    = SurfaceFrameLayout.borderCellsFor(toolbarContent)
    val content        = SurfaceFrameLayout(frameRect, borderCells).contentRect
    val bounds         = logicalRect(content.x, content.y, content.width, content.height)
    val contentWidth   = content.width.max(1)
    val items          = ContextualToolbar.itemsFor(state)
    val normalized     = toolbarState.normalized(items)
    val itemGapRows    = state.effectiveUiElementGap
    val itemTargetRows = SurfaceFrameLayout.itemTargetRowsFor(toolbarContent, state.persisted.config)

    val resolvedRows =
      ContextualToolbarContentResolver.resolve(toolbarState, state, frameRect, SurfaceRenderMode.Floating).rows

    val slots = SurfaceFrameLayout.contentRowSlotsFor(
      content,
      resolvedRows.size,
      hasHeader = false,
      hasFooter = false,
      itemGapRows = itemGapRows,
      itemTargetRows = itemTargetRows
    )

    val rowBoxes = slots.collect {
      case SurfaceContentRowSlot(SurfaceContentRowKind.Item(index), y) if resolvedRows.isDefinedAt(index) =>
        toRowBox(resolvedRows(index), rowRect(bounds, y - content.y))
    }

    val topLevelRows = ContextualToolbarLayout.rowGroups(items, contentWidth, normalized.displayMode)
    val topLevelHits = topLevelItemHitRegions(topLevelRows, contentWidth, normalized.displayMode, bounds, slots)

    val detailHits = normalized.detailState match
      case Some(ContextualToolbarDetailState.Dropdown(itemId, _)) =>
        val optionGroups = ContextualToolbarLayout.detailRowGroups(normalized, items, contentWidth)
        dropdownHitRegions(itemId, optionGroups, contentWidth, bounds, slots, topLevelRows.length)
      case Some(ContextualToolbarDetailState.Input(itemId, _)) =>
        inputHitRegion(itemId, contentWidth, bounds, slots, topLevelRows.length).toList
      case None =>
        Nil

    plan(bounds, rowBoxes, topLevelHits ++ detailHits)

  private def topLevelItemHitRegions(
    topLevelRows: List[List[ContextualToolbarItem]],
    contentWidth: Int,
    mode: com.serenity.config.ToolbarDisplayMode,
    bounds: LogicalPixelRect,
    slots: List[SurfaceContentRowSlot]
  ): List[SurfaceHitRegion] =
    topLevelRows.zipWithIndex.flatMap {
      case (rowItems, rowIndex) =>
        slotY(slots, rowIndex).toList.flatMap { y =>
          val offset         = topLevelRows.take(rowIndex).map(_.length).sum
          val widths         = ContextualToolbarLayout.itemCellWidths(rowItems, contentWidth, mode)
          val leadingPadding = ContextualToolbarLayout.rowLeadingPadding(rowItems, contentWidth, mode)
          rowItems
            .zip(widths)
            .zipWithIndex
            .foldLeft((leadingPadding, List.empty[SurfaceHitRegion])) {
              case ((cursor, acc), ((item, width), localIndex)) =>
                val hit    = ContextualToolbarHit.TopLevelItem(offset + localIndex)
                val region = hitRegion(hit, bounds.x + cursor, y, width)
                val separatorWidth =
                  if ContextualToolbar.hasTrailingGroupSeparator(item, rowItems.lift(localIndex + 1)) then 1 else 0
                val gapWidth = if localIndex < rowItems.length - 1 then 1 else 0
                (cursor + width + separatorWidth + gapWidth, acc :+ region)
            }
            ._2
        }
    }

  private def dropdownHitRegions(
    itemId: String,
    optionGroups: List[List[CommandOption]],
    contentWidth: Int,
    bounds: LogicalPixelRect,
    slots: List[SurfaceContentRowSlot],
    topLevelRowCount: Int
  ): List[SurfaceHitRegion] =
    optionGroups.zipWithIndex.flatMap {
      case (rowOptions, detailRowIndex) =>
        slotY(slots, topLevelRowCount + detailRowIndex).toList.flatMap { y =>
          val offset = optionGroups.take(detailRowIndex).map(_.length).sum
          optionColumnBoundaries(rowOptions.length, contentWidth).zipWithIndex.map {
            case ((lower, upper), localIndex) =>
              val hit = ContextualToolbarHit.DropdownOption(itemId, offset + localIndex)
              hitRegion(hit, bounds.x + lower, y, upper - lower)
          }
        }
    }

  private def inputHitRegion(
    itemId: String,
    contentWidth: Int,
    bounds: LogicalPixelRect,
    slots: List[SurfaceContentRowSlot],
    topLevelRowCount: Int
  ): Option[SurfaceHitRegion] =
    slotY(slots, topLevelRowCount).map { y =>
      hitRegion(ContextualToolbarHit.InputDetail(itemId), bounds.x, y, contentWidth)
    }

  /** Column boundaries an evenly-divided row of `count` options occupies within `width` columns, matching
    * `ContextualToolbarLayout.hitAt`'s `(columnOffset * count) / width` proportional lookup exactly: boundary `i`
    * starts at the smallest column whose proportional index is `i`.
    */
  private def optionColumnBoundaries(count: Int, width: Int): List[(Int, Int)] =
    if count <= 0 || width <= 0 then Nil
    else
      (0 until count).toList.map { index =>
        val lower = ceilDiv(index * width, count)
        val upper = if index == count - 1 then width else ceilDiv((index + 1) * width, count)
        (lower, upper)
      }

  private def ceilDiv(numerator: Int, denominator: Int): Int =
    (numerator + denominator - 1) / denominator

  private def slotY(slots: List[SurfaceContentRowSlot], index: Int): Option[Int] =
    slots.collectFirst { case SurfaceContentRowSlot(SurfaceContentRowKind.Item(`index`), y) => y }

  private def hitRegion(hit: ContextualToolbarHit, x: Double, y: Int, width: Int): SurfaceHitRegion =
    val id = focusId(hit)
    SurfaceHitRegion(
      rect = LogicalPixelRect(x, y.toDouble, width.toDouble, 1.0),
      focusId = id,
      actionId = Some(SurfaceActionId(id.value)),
      semanticLabel = semanticLabelFor(hit)
    )

  private def semanticLabelFor(hit: ContextualToolbarHit): String =
    hit match
      case ContextualToolbarHit.TopLevelItem(index)            => s"toolbar item $index"
      case ContextualToolbarHit.DropdownOption(itemId, option) => s"$itemId option $option"
      case ContextualToolbarHit.InputDetail(itemId)            => s"$itemId input"

  private def toRowBox(row: OverlayRow, rect: LogicalPixelRect): SurfacePaintBox =
    val indent = row.leadingPadding.max(0)
    SurfacePaintBox(
      kind = SurfacePaintKind.Text,
      rect = rect.copy(x = rect.x + indent, width = (rect.width - indent).max(0.0)),
      text = Some(row.plainText),
      selected = row.selected,
      cursorOffset = row.cursorColumn,
      segments = row.segments,
      layout = row.layout match
        case OverlayRowLayout.Distributed        => SurfacePaintLayout.Distributed
        case OverlayRowLayout.Plain              => SurfacePaintLayout.Plain
        case OverlayRowLayout.Split              => SurfacePaintLayout.Split
        case OverlayRowLayout.Columns            => SurfacePaintLayout.Columns
        case OverlayRowLayout.PriorityColumns    => SurfacePaintLayout.Plain
        case OverlayRowLayout.List(shape, parts) => SurfacePaintLayout.List(shape, parts)
    )

  private def plan(
    bounds: LogicalPixelRect,
    paintBoxes: List[SurfacePaintBox],
    hitRegions: List[SurfaceHitRegion]
  ): ResolvedSurfaceComposition =
    val clippedBoxes = paintBoxes.flatMap(box => box.rect.intersection(bounds).map(rect => box.copy(rect = rect)))
    val clippedHits  = hitRegions.flatMap(hit => hit.rect.intersection(bounds).map(rect => hit.copy(rect = rect)))
    ResolvedSurfaceComposition(
      bounds = bounds,
      intrinsicSize = SurfaceIntrinsicSize(bounds.width, bounds.height),
      paintBoxes = clippedBoxes,
      hitRegions = clippedHits,
      focusOrder = clippedHits.map(_.focusId)
    )

  private def rowRect(bounds: LogicalPixelRect, row: Int): LogicalPixelRect =
    LogicalPixelRect(
      bounds.x,
      bounds.y + row,
      bounds.width,
      math.min(1.0, math.max(0.0, bounds.bottom - bounds.y - row))
    )

  private def logicalRect(x: Int, y: Int, width: Int, height: Int): LogicalPixelRect =
    LogicalPixelRect(x.toDouble, y.toDouble, width.toDouble, height.toDouble)
