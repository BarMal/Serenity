package com.serenity.state.manager

import cats.syntax.all.*
import com.serenity.command.{Command, WindowCommands}
import com.serenity.keystroke.events.MouseClick
import com.serenity.state.components.MenuBarDropdown
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, Transition}
import com.serenity.ui.layout.{
  LayoutEngine,
  LayoutRect,
  MenuBarSurfaceComposition,
  ResolvedSurfaceComposition,
  SurfaceFocusId,
  TitleBarRow,
  TitleBarSurfaceComposition
}

/** The pointer on the in-app menu bar's row: a click on a title opens its menu under it, or closes it when it is the
  * open one, and while a menu is open, the title under the pointer takes over. A click on the row off the titles closes
  * the open menu and is claimed either way, so it never reaches the editor beneath.
  *
  * `menuFor` makes a title's menu, handing focus back to the focus given when it closes; every title's menu is made as
  * the first opens.
  */
private[serenity] object MenuBarMouseHitTesting:

  type MenuFor = (Int, Focus) => Option[ContextMenu]

  def click(click: MouseClick, state: AppState, menuFor: MenuFor): Transition[Boolean] =
    barRect(state) match
      case Some(rect) if rect.contains(click.col, click.row) =>
        val bar = state.runtime.menuBar
        controlAt(state, rect, click.col, click.row) match
          case Some(kind) => Transition.emit(AppEffect.ExecuteCommand(commandFor(kind))).as(true)
          case None =>
            val next: AppState => AppState = titleAt(state, rect, click.col, click.row) match
              case Some(title) if bar.open.contains(title) => _.withoutContextMenu
              case Some(title)                             => opened(_, title, menuFor)
              case None if bar.open.isDefined              => _.withoutContextMenu
              case None                                    => identity
            Transition.modify(next).as(true)
      case _ => Transition.pure(false)

  private def commandFor(kind: WindowControlKind): Command = kind match
    case WindowControlKind.Minimize                             => WindowCommands.minimize
    case WindowControlKind.Maximize | WindowControlKind.Restore => WindowCommands.toggleMaximize
    case WindowControlKind.Close                                => WindowCommands.quit

  /** `true` while the pointer is over the bar, whose titles and window controls are controls. */
  def hover(col: Int, row: Int, state: AppState): Transition[Boolean] =
    val bar = state.runtime.menuBar
    barRect(state).filter(_.contains(col, row)) match
      case None => hoveredControl(None).as(false)
      case Some(rect) =>
        val marked = hoveredControl(controlAt(state, rect, col, row))
        (bar.open, titleAt(state, rect, col, row)) match
          case (Some(open), Some(title)) if open != title =>
            marked *> Transition.modify(MenuBarDropdown.opened(_, title)).as(true)
          case _ => marked.as(true)

  /** Changes the state only when the control under the pointer changes, so moving within one asks for no repaint. */
  private def hoveredControl(kind: Option[WindowControlKind]): Transition[Unit] =
    Transition.modify(state =>
      if state.runtime.titleBar.hovered == kind then state
      else state.copy(runtime = state.runtime.copy(titleBar = state.runtime.titleBar.copy(hovered = kind)))
    )

  /** `title`'s menu open under it; every title's menu is made first if none is open. */
  def opened(state: AppState, title: Int, menuFor: MenuFor): AppState =
    val bar = state.runtime.menuBar
    val withMenus =
      if bar.open.isDefined then state
      else
        val made = bar.titles.indices.toVector.flatMap(index => menuFor(index, focusBeneathMenus(state)))
        state.copy(runtime = state.runtime.copy(menuBar = bar.withMenus(made)))
    MenuBarDropdown.opened(withMenus, title)

  /** What the menus act on: under an open context menu, what that menu acts on rather than the menu itself. */
  private def focusBeneathMenus(state: AppState): Focus =
    state.contextMenuSurface
      .map(_.content)
      .collect { case SurfaceContent.ContextMenu(menu) => menu.targetFocus }
      .getOrElse(state.persisted.focus)

  private def barRect(state: AppState): Option[LayoutRect] =
    state.runtime.viewportSize.flatMap(LayoutEngine.calculateLayoutWithUI(state, _).menuBarRect)

  /** What the row shows: a drawn title bar's, with its title and controls, or a menu bar's titles alone. */
  private def row(state: AppState, rect: LayoutRect): ResolvedSurfaceComposition =
    val bar = state.runtime.menuBar
    if state.runtime.titleBar.drawn then TitleBarSurfaceComposition.forRow(TitleBarRow.of(state, Nil), rect)
    else MenuBarSurfaceComposition.forTitles(bar.titles, bar.open, rect)

  private def hitAt(state: AppState, rect: LayoutRect, col: Int, row: Int): Option[SurfaceFocusId] =
    this.row(state, rect).hitAt(col + 0.5, row + 0.5).map(_.focusId)

  private def titleAt(state: AppState, rect: LayoutRect, col: Int, row: Int): Option[Int] =
    hitAt(state, rect, col, row).flatMap(MenuBarSurfaceComposition.titleIndexOf)

  private def controlAt(state: AppState, rect: LayoutRect, col: Int, row: Int): Option[WindowControlKind] =
    hitAt(state, rect, col, row).flatMap(TitleBarSurfaceComposition.controlKindOf)
