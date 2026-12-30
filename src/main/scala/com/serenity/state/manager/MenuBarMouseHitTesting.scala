package com.serenity.state.manager

import cats.syntax.all.*
import com.serenity.keystroke.events.MouseClick
import com.serenity.state.models.{AppState, MenuBarState}
import com.serenity.state.reducers.Transition
import com.serenity.ui.layout.{LayoutEngine, LayoutRect, MenuBarSurfaceComposition}

/** The pointer on the in-app menu bar's row: a click on a title opens its menu or closes it when it is the open one,
  * and while a menu is open, the title under the pointer takes over. A click on the row off the titles closes the open
  * menu and is claimed either way, so it never reaches the editor beneath.
  */
private[manager] object MenuBarMouseHitTesting:

  def click(click: MouseClick, state: AppState): Transition[Boolean] =
    barRect(state) match
      case Some(rect) if rect.contains(click.col, click.row) =>
        val bar = state.runtime.menuBar
        val next = titleAt(bar, rect, click.col, click.row) match
          case Some(title) if bar.open.contains(title) => bar.closed
          case Some(title)                             => bar.opened(title)
          case None                                    => bar.closed
        Transition.modify(withBar(_, next)).as(true)
      case _ => Transition.pure(false)

  /** `true` while the pointer is over the bar, whose titles are controls. */
  def hover(col: Int, row: Int, state: AppState): Transition[Boolean] =
    val bar = state.runtime.menuBar
    barRect(state).filter(_.contains(col, row)) match
      case None => Transition.pure(false)
      case Some(rect) =>
        (bar.open, titleAt(bar, rect, col, row)) match
          case (Some(open), Some(title)) if open != title => Transition.modify(withBar(_, bar.opened(title))).as(true)
          case _                                          => Transition.pure(true)

  private def barRect(state: AppState): Option[LayoutRect] =
    state.runtime.viewportSize.flatMap(LayoutEngine.calculateLayoutWithUI(state, _).menuBarRect)

  private def titleAt(bar: MenuBarState, rect: LayoutRect, col: Int, row: Int): Option[Int] =
    MenuBarSurfaceComposition
      .forTitles(bar.titles, bar.open, rect)
      .hitAt(col + 0.5, row + 0.5)
      .flatMap(hit => MenuBarSurfaceComposition.titleIndexOf(hit.focusId))

  private def withBar(state: AppState, bar: MenuBarState): AppState =
    state.copy(runtime = state.runtime.copy(menuBar = bar))
