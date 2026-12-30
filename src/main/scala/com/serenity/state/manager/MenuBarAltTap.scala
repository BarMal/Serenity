package com.serenity.state.manager

import com.serenity.state.models.{AppState, MenuBarState}

/** A tap of Alt on its own, as menu bars everywhere take it: the first menu opens with the keyboard in it, and the next
  * tap closes it. A bar shown only for Alt shows while its menu is open.
  */
private[serenity] object MenuBarAltTap:

  def tapped(state: AppState, menuFor: MenuBarMouseHitTesting.MenuFor): AppState =
    val bar = state.runtime.menuBar
    if bar.open.isDefined then state.withoutContextMenu
    else if bar.presence == MenuBarState.Presence.Absent || bar.titles.isEmpty then state
    else
      val revealed = state.copy(runtime = state.runtime.copy(menuBar = bar.revealed))
      val opened   = MenuBarMouseHitTesting.opened(revealed, 0, menuFor)
      if opened.runtime.menuBar.open.isDefined then opened else state
