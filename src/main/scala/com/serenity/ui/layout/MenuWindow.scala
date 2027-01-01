package com.serenity.ui.layout

import com.serenity.state.models.ContextMenu

/** The items a menu shows, and whether a row above or below them says there are more that way. */
final private[layout] case class MenuWindow(items: SurfaceItemWindow, above: Boolean, below: Boolean):

  def chromeRows: Int = (if above then 1 else 0) + (if below then 1 else 0)

  def kinds: List[SurfaceContentRowKind] =
    Option.when(above)(SurfaceContentRowKind.Header).toList :::
      List.tabulate(items.rowCount)(SurfaceContentRowKind.Item(_)) :::
      Option.when(below)(SurfaceContentRowKind.Footer).toList

private[layout] object MenuWindow:

  private val MarksMore = true

  /** The items around the one `menu` is scrolled to. `fitting` is how many items there is room for beside a row above
    * them, a row below them, or both.
    */
  def of(menu: ContextMenu, fitting: (Boolean, Boolean) => Int): MenuWindow =
    val count   = menu.items.size
    val whole   = fitting(false, false).max(math.min(count, 1))
    val between = fitting(true, true)
    if count <= whole || between < 1 || !MarksMore then
      MenuWindow(SurfaceItemWindow.around(menu.centre, count, whole), above = false, below = false)
    else
      val middle = SurfaceItemWindow.around(menu.centre, count, between)
      if middle.offset == 0 then MenuWindow(SurfaceItemWindow(0, fitting(false, true)), above = false, below = true)
      else if middle.offset + between >= count then
        val shown = fitting(true, false)
        MenuWindow(SurfaceItemWindow(count - shown, shown), above = true, below = false)
      else MenuWindow(middle, above = true, below = true)
