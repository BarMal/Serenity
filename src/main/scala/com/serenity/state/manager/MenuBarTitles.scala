package com.serenity.state.manager

import com.serenity.state.models.{AppState, MenuBarState}

/** The drawn menu bar's titles are the menus the editing context offers, so they are made again whenever a commit shows
  * the bar or changes the mode or the shell: a menu that a mode leaves empty has no title.
  */
private[manager] object MenuBarTitles:

  def settled(previous: AppState, next: Model): Model =
    val (was, now) = (previous.runtime.menuBar, next.app.runtime.menuBar)
    val shown      = now.presence != MenuBarState.Presence.Absent
    if !shown || (was.presence == now.presence && sameMenus(previous, next.app)) then next
    else
      val titles = MenuBarCatalog.forThisOs.titles(next.app)
      next.copy(app = next.app.copy(runtime = next.app.runtime.copy(menuBar = now.copy(titles = titles))))

  private def sameMenus(previous: AppState, next: AppState): Boolean =
    previous.persisted.config.appMode == next.persisted.config.appMode &&
      previous.runtime.capabilities == next.runtime.capabilities
