package com.serenity.ui.layout

import com.serenity.config.AppConfigOps.*
import com.serenity.state.models.{AppState, ContextMenu, ContextMenuAction, ContextMenuItem, SurfaceContent}

/** Declarative composition plan for the editor's right-click context menu (issue #819, slice 2). Mirrors
  * `ModalSurfaceComposition`'s pattern: one resolved plan produces both the paint boxes and the hit regions, from the
  * exact same `SurfaceFrameLayout.contentRowSlotsFor` row positions the pre-migration renderer and
  * `EditorContextMenuHitTesting` previously called independently -- so painting and mouse hit-testing can no longer
  * drift apart on where a row sits.
  */
object ContextMenuSurfaceComposition:

  private val RowPaddingCells = 1

  // The check mark's column, kept on every row of a menu with an item that is on or off, so the labels line up.
  private val CheckMark   = "✓ "
  val SubmenuArrow        = "▸"
  val MoreAbove           = "▴"
  val MoreBelow           = "▾"
  private val CheckColumn = "  "
  private val KeyGapCells = 2

  private def hasCheckColumn(menu: ContextMenu): Boolean = menu.items.exists(_.checked.isDefined)

  private def shownLabel(menu: ContextMenu, item: ContextMenuItem): String =
    if !hasCheckColumn(menu) then item.label
    else (if item.checked.contains(true) then CheckMark else CheckColumn) + item.label

  /** The cells of a grid that show every item, one row each at `itemTargetRows`/`itemGapRows`. */
  def frameHeight(menu: ContextMenu, itemGapRows: Double = 0.0, itemTargetRows: Int = 1): Int =
    SurfaceFrameLayout.frameHeightForItemRows(
      itemRows = menu.items.length,
      hasHeader = false,
      hasFooter = false,
      borderCells = SurfaceFrameLayout.DefaultBorderCells,
      itemGapRows = itemGapRows,
      itemTargetRows = itemTargetRows
    )

  /** The cells of the menu's widest row with a cell of padding each side -- the content width, before the frame's
    * border.
    */
  def preferredWidth(menu: ContextMenu): Int =
    val items = menu.items.map(item =>
      CharWidth.ofText(shownLabel(menu, item)) + keyOf(item).fold(0)(key => KeyGapCells + CharWidth.ofText(key))
    )
    items.maxOption.getOrElse(0) + (2 * RowPaddingCells)

  /** The menu in `frameRect` as `state` has its rows: as tall as the interface font and density make them where text is
    * measured, and whole cells on a grid. Painting, the mouse, submenus and assistive technology all read this one.
    */
  def forState(menu: ContextMenu, frameRect: LayoutRect, state: AppState): ResolvedSurfaceComposition =
    composed(menu, rowsFor(menu, frameRect, state))

  /** The cell in the middle of each row, for what places rows by whole cells. */
  def rowSlots(menu: ContextMenu, frameRect: LayoutRect, state: AppState): List[SurfaceContentRowSlot] =
    rowsFor(menu, frameRect, state).rects.map((kind, rect) =>
      SurfaceContentRowSlot(kind, math.floor(rect.y + rect.height / 2).toInt)
    )

  /** Where each row of a menu's `window` is, inside `bounds`. */
  final private case class PlacedRows(
      bounds: LogicalPixelRect,
      window: MenuWindow,
      rects: List[(SurfaceContentRowKind, LogicalPixelRect)],
      frame: Option[LogicalPixelRect] = None
  )

  private def composed(menu: ContextMenu, rows: PlacedRows): ResolvedSurfaceComposition =
    plan(rows.bounds, boxesFor(menu, rows)).copy(frame = rows.frame)

  private def rowsFor(menu: ContextMenu, frameRect: LayoutRect, state: AppState): PlacedRows =
    MenuRowHeight.of(state) match
      case Some(row) => measured(menu, frameRect, row, row.topPx(menu, state))
      case None =>
        val (gapRows, targetRows) = gridRows(menu, state)
        onGrid(menu, frameRect, gapRows, targetRows)

  /** The cells a frame needs for every row [[forState]] would like to give `menu`. */
  def frameHeightFor(menu: ContextMenu, state: AppState): Int =
    MenuRowHeight.of(state) match
      case Some(row) =>
        row.cellsFor(row.topPx(menu, state) + row.frameHeightPx(chrome = 0, menu.items.size))
      case None =>
        val (gapRows, targetRows) = gridRows(menu, state)
        frameHeight(menu, gapRows, targetRows)

  private def gridRows(menu: ContextMenu, state: AppState): (Double, Int) =
    (
      state.persisted.config.effectiveCommandRunnerItemGapRows,
      SurfaceFrameLayout.itemTargetRowsFor(SurfaceContent.ContextMenu(menu), state)
    )

  /** Rows one under another in a frame that is as tall as they and its padding are, `topPx` down the cells of
    * `frameRect`.
    */
  private def measured(menu: ContextMenu, frameRect: LayoutRect, row: MenuRowHeight, topPx: Int): PlacedRows =
    val roomPx = frameRect.height * row.gridPx - topPx
    val window = MenuWindow.of(
      menu,
      (above, below) => row.itemsIn(roomPx, chrome = (if above then 1 else 0) + (if below then 1 else 0))
    )
    val heightPx = row.frameHeightPx(window.chromeRows, window.items.rowCount)
    val content  = SurfaceFrameLayout(frameRect).contentRect
    val bounds = LogicalPixelRect(
      content.x.toDouble,
      frameRect.y + row.inCells(topPx + row.paddingPx),
      content.width.toDouble,
      row.inCells(heightPx - 2 * row.paddingPx)
    )
    val rows = window.kinds.zipWithIndex.map { (kind, index) =>
      val down = index * row.px + gapsAbove(kind, window.items.rowCount) * row.gapPx
      kind -> LogicalPixelRect(
        bounds.x,
        frameRect.y + row.inCells(topPx + row.paddingPx + down),
        bounds.width,
        row.inCells(row.px)
      )
    }
    val frame = LogicalPixelRect(
      frameRect.x.toDouble,
      frameRect.y + row.inCells(topPx),
      frameRect.width.toDouble,
      row.inCells(heightPx)
    )
    PlacedRows(bounds, window, rows, Some(frame))

  private def gapsAbove(kind: SurfaceContentRowKind, shownItems: Int): Int =
    kind match
      case SurfaceContentRowKind.Item(index) => index
      case SurfaceContentRowKind.Footer      => (shownItems - 1).max(0)
      case _                                 => 0

  def itemFocusId(index: Int): SurfaceFocusId = SurfaceFocusId(s"context-menu-item-$index")

  private val MorePrefix = "context-menu-more-"

  private def moreFocusId(next: Int): SurfaceFocusId = SurfaceFocusId(s"$MorePrefix$next")

  /** The item a click on `hit` scrolls to, where it is a row that says there are more. */
  def scrollsTo(hit: SurfaceHitRegion): Option[Int] =
    Option(hit.focusId.value).filter(_.startsWith(MorePrefix)).flatMap(_.stripPrefix(MorePrefix).toIntOption)

  def forMenu(
    menu: ContextMenu,
    frameRect: LayoutRect,
    itemGapRows: Double = 0.0,
    itemTargetRows: Int = 1
  ): ResolvedSurfaceComposition =
    composed(menu, onGrid(menu, frameRect, itemGapRows, itemTargetRows))

  private def onGrid(
    menu: ContextMenu,
    frameRect: LayoutRect,
    itemGapRows: Double,
    itemTargetRows: Int
  ): PlacedRows =
    val content = SurfaceFrameLayout(frameRect).contentRect
    val bounds  = logicalRect(content.x, content.y, content.width, content.height)
    val window = MenuWindow.of(
      menu,
      (above, below) =>
        SurfaceFrameLayout(frameRect)
          .visibleItemRows(above, below, itemGapRows = itemGapRows, itemTargetRows = itemTargetRows)
    )
    val slots = SurfaceFrameLayout.contentRowSlotsFor(
      content,
      window.items.rowCount,
      hasHeader = window.above,
      hasFooter = window.below,
      itemGapRows = itemGapRows,
      itemTargetRows = itemTargetRows
    )

    PlacedRows(bounds, window, slots.map(slot => slot.kind -> rowRect(bounds, slot.y - content.y)))

  private def boxesFor(menu: ContextMenu, rows: PlacedRows): List[SurfacePaintBox] =
    val visibleItems = rows.window.items.slice(menu.items)
    val first        = rows.window.items.offset
    // Measured text is drawn a little to the right of its box's edge.
    val arrowCells = if rows.frame.isDefined then 3 else 1
    def arrowIn(rect: LogicalPixelRect): LogicalPixelRect =
      val down = math.floor((rect.width - arrowCells).max(0.0) / 2)
      rect.copy(x = rect.x + down, width = rect.width - down)
    rows.rects.flatMap { (kind, rect) =>
      kind match
        case SurfaceContentRowKind.Header => Some(moreBox(MoreAbove, first - 1, arrowIn(rect)))
        case SurfaceContentRowKind.Item(index) =>
          visibleItems.lift(index).map(item => itemBox(menu, item, index, first + index, rect))
        case SurfaceContentRowKind.Footer =>
          Some(moreBox(MoreBelow, first + rows.window.items.rowCount, arrowIn(rect)))
        case SurfaceContentRowKind.KeyHint => None
    }

  private def itemBox(
    menu: ContextMenu,
    item: ContextMenuItem,
    shownIndex: Int,
    index: Int,
    rect: LogicalPixelRect
  ): SurfacePaintBox =
    val box = actionBox(
      shownLabel(menu, item),
      SurfaceActionId(s"context-menu-item-$index"),
      itemFocusId(index),
      selected = index == menu.selectedIndex,
      rect
    ).copy(dividerAbove = item.startsGroup && shownIndex > 0)
    withKey(box, item, letterAt(menu, item))

  private def plan(bounds: LogicalPixelRect, boxes: List[SurfacePaintBox]): ResolvedSurfaceComposition =
    val clipped = boxes.flatMap(box => box.rect.intersection(bounds).map(rect => box.copy(rect = rect)))
    val hits = clipped.flatMap { box =>
      for
        focusId <- box.focusId
        label   <- box.semanticLabel
      yield SurfaceHitRegion(box.rect.copy(x = bounds.x, width = bounds.width), focusId, box.actionId, label)
    }
    ResolvedSurfaceComposition(
      bounds = bounds,
      intrinsicSize = SurfaceIntrinsicSize(bounds.width, bounds.height),
      paintBoxes = clipped,
      hitRegions = hits,
      focusOrder = hits.filter(_.actionId.isDefined).map(_.focusId)
    )

  /** What goes on the right of the row: the key that does the same, or the arrow of a row that opens a submenu. */
  private def keyOf(item: ContextMenuItem): Option[String] =
    item.action match
      case ContextMenuAction.Open(_) => Some(SubmenuArrow)
      case _                         => item.accelerator

  /** Where the item's letter falls in the label as shown, after any check column. */
  private def letterAt(menu: ContextMenu, item: ContextMenuItem): Option[Int] =
    item.mnemonic.map(_ + shownLabel(menu, item).length - item.label.length)

  /** A key goes on the right of its row, muted; a disabled item is muted whole; a letter is underlined in the label. */
  private def withKey(box: SurfacePaintBox, item: ContextMenuItem, letter: Option[Int]): SurfacePaintBox =
    val labelTone = if item.enabled then OverlayTone.Normal else OverlayTone.Muted
    val label     = OverlaySegment(box.text.getOrElse(""), selected = box.selected, tone = labelTone, mnemonic = letter)
    keyOf(item) match
      case Some(key) =>
        box.copy(
          segments = List(label, OverlaySegment(key, selected = box.selected, tone = OverlayTone.Muted)),
          layout = SurfacePaintLayout.Split
        )
      case None if letter.isDefined => box.copy(segments = List(label))
      case None                     => box.copy(tone = labelTone)

  /** The row that says there are more items past the last one shown, `next` being the nearest of them. */
  private def moreBox(arrow: String, next: Int, rect: LogicalPixelRect): SurfacePaintBox =
    SurfacePaintBox(
      SurfacePaintKind.Text,
      rect,
      text = Some(arrow),
      focusId = Some(moreFocusId(next)),
      semanticLabel = Some("More"),
      tone = OverlayTone.Muted
    )

  private def actionBox(
    label: String,
    actionId: SurfaceActionId,
    focusId: SurfaceFocusId,
    selected: Boolean,
    rect: LogicalPixelRect
  ): SurfacePaintBox =
    SurfacePaintBox(
      kind = SurfacePaintKind.ActionItem,
      rect = rect,
      text = Some(label),
      focusId = Some(focusId),
      actionId = Some(actionId),
      semanticLabel = Some(label),
      selected = selected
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
