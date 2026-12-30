package com.serenity.ui.layout

import com.serenity.state.models.{ContextMenu, ContextMenuAction, ContextMenuItem}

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
  private val CheckColumn = "  "
  private val KeyGapCells = 2

  private def hasCheckColumn(menu: ContextMenu): Boolean = menu.items.exists(_.checked.isDefined)

  private def shownLabel(menu: ContextMenu, item: ContextMenuItem): String =
    if !hasCheckColumn(menu) then item.label
    else (if item.checked.contains(true) then CheckMark else CheckColumn) + item.label

  /** The context menu's frame height: header, one row per item at `itemTargetRows`/`itemGapRows`, and a selection-count
    * footer whenever it has items -- the same `SurfaceFrameLayout.frameHeightForItemRows` call
    * `FloatingSurfaceLayout`'s `ContextMenu` case used to make inline, mirroring `ModalSurfaceComposition.frameHeight`.
    */
  def frameHeight(menu: ContextMenu, itemGapRows: Double = 0.0, itemTargetRows: Int = 1): Int =
    SurfaceFrameLayout.frameHeightForItemRows(
      itemRows = menu.items.length,
      hasHeader = true,
      hasFooter = menu.items.nonEmpty,
      borderCells = SurfaceFrameLayout.DefaultBorderCells,
      itemGapRows = itemGapRows,
      itemTargetRows = itemTargetRows
    )

  /** The cells of the menu's widest row (title, item label or selection-count footer) with a cell of padding each side
    * -- the content width, before the frame's border.
    */
  def preferredWidth(menu: ContextMenu): Int =
    val footer = Option.when(menu.items.nonEmpty)(s"${menu.items.length}/${menu.items.length}")
    val items = menu.items.map(item =>
      CharWidth.ofText(shownLabel(menu, item)) + keyOf(item).fold(0)(key => KeyGapCells + CharWidth.ofText(key))
    )
    val rows = (menu.title :: footer.toList).map(CharWidth.ofText) ++ items
    rows.maxOption.getOrElse(0) + (2 * RowPaddingCells)

  def itemFocusId(index: Int): SurfaceFocusId = SurfaceFocusId(s"context-menu-item-$index")

  def forMenu(
    menu: ContextMenu,
    frameRect: LayoutRect,
    itemGapRows: Double = 0.0,
    itemTargetRows: Int = 1
  ): ResolvedSurfaceComposition =
    val content   = SurfaceFrameLayout(frameRect).contentRect
    val bounds    = logicalRect(content.x, content.y, content.width, content.height)
    val hasFooter = menu.items.nonEmpty
    val itemWindow = SurfaceFrameLayout(frameRect).itemWindow(
      itemCount = menu.items.size,
      selectedIndex = menu.selectedIndex,
      hasHeader = true,
      hasFooter = hasFooter,
      itemGapRows = itemGapRows,
      itemTargetRows = itemTargetRows
    )
    val visibleItems = itemWindow.slice(menu.items)
    val slots = SurfaceFrameLayout.contentRowSlotsFor(
      content,
      itemWindow.rowCount,
      hasHeader = true,
      hasFooter = hasFooter,
      itemGapRows = itemGapRows,
      itemTargetRows = itemTargetRows
    )

    val headerBoxes = slots.collect {
      case SurfaceContentRowSlot(SurfaceContentRowKind.Header, y) =>
        textBox(menu.title, rowRect(bounds, y - content.y))
    }

    val itemBoxes = slots.collect {
      case SurfaceContentRowSlot(SurfaceContentRowKind.Item(index), y) if visibleItems.isDefinedAt(index) =>
        val absoluteIndex = index + itemWindow.offset
        val item          = visibleItems(index)
        val box = actionBox(
          shownLabel(menu, item),
          SurfaceActionId(s"context-menu-item-$absoluteIndex"),
          itemFocusId(absoluteIndex),
          selected = absoluteIndex == menu.selectedIndex,
          rowRect(bounds, y - content.y)
        ).copy(dividerAbove = item.startsGroup && index > 0)
        withKey(box, item, letterAt(menu, item))
    }

    val footerBoxes = slots.collect {
      case SurfaceContentRowSlot(SurfaceContentRowKind.Footer, y) =>
        textBox(s"${menu.selectedIndex + 1}/${menu.items.length}", rowRect(bounds, y - content.y))
    }

    plan(bounds, headerBoxes ++ itemBoxes ++ footerBoxes)

  private def plan(bounds: LogicalPixelRect, boxes: List[SurfacePaintBox]): ResolvedSurfaceComposition =
    val clipped = boxes.flatMap(box => box.rect.intersection(bounds).map(rect => box.copy(rect = rect)))
    val hits = clipped.flatMap { box =>
      for
        focusId <- box.focusId
        label   <- box.semanticLabel
      yield SurfaceHitRegion(box.rect, focusId, box.actionId, label)
    }
    ResolvedSurfaceComposition(
      bounds = bounds,
      intrinsicSize = SurfaceIntrinsicSize(bounds.width, bounds.height),
      paintBoxes = clipped,
      hitRegions = hits,
      focusOrder = hits.map(_.focusId)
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

  private def textBox(text: String, rect: LogicalPixelRect): SurfacePaintBox =
    SurfacePaintBox(SurfacePaintKind.Text, rect, text = Some(text), semanticLabel = Some(text))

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
