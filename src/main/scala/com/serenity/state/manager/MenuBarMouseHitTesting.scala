package com.serenity.state.manager

import cats.syntax.all.*
import com.serenity.keystroke.events.MouseClick
import com.serenity.state.models.*
import com.serenity.state.reducers.Transition
import com.serenity.ui.layout.{LayoutEngine, LayoutRect, MenuBarSurfaceComposition}

/** The pointer on the in-app menu bar's row: a click on a title opens its menu under it, or closes it when it is the
  * open one, and while a menu is open, the title under the pointer takes over. A click on the row off the titles closes
  * the open menu and is claimed either way, so it never reaches the editor beneath.
  *
  * `menuFor` gives a title's menu, handing focus back to the focus given when it closes.
  */
private[manager] object MenuBarMouseHitTesting:

  type MenuFor = (Int, Focus) => Option[ContextMenu]

  /** The one context menu there is, which a menu bar's menu is too. */
  val DropdownId: SurfaceId = SurfaceId("context-menu")

  def click(click: MouseClick, state: AppState, menuFor: MenuFor): Transition[Boolean] =
    barRect(state) match
      case Some(rect) if rect.contains(click.col, click.row) =>
        val bar = state.runtime.menuBar
        val next: AppState => AppState = titleAt(bar, rect, click.col, click.row) match
          case Some(title) if bar.open.contains(title) => _.withoutContextMenu
          case Some(title)                             => opened(_, title, rect, menuFor)
          case None if bar.open.isDefined              => _.withoutContextMenu
          case None                                    => identity
        Transition.modify(next).as(true)
      case _ => Transition.pure(false)

  /** `true` while the pointer is over the bar, whose titles are controls. */
  def hover(col: Int, row: Int, state: AppState, menuFor: MenuFor): Transition[Boolean] =
    val bar = state.runtime.menuBar
    barRect(state).filter(_.contains(col, row)) match
      case None => Transition.pure(false)
      case Some(rect) =>
        (bar.open, titleAt(bar, rect, col, row)) match
          case (Some(open), Some(title)) if open != title =>
            Transition.modify(opened(_, title, rect, menuFor)).as(true)
          case _ => Transition.pure(true)

  /** `title`'s menu open under it, in place of any menu open now, which keeps the focus it is to hand back. */
  def opened(state: AppState, title: Int, rect: LayoutRect, menuFor: MenuFor): AppState =
    val bar      = state.runtime.menuBar
    val existing = openMenu(state)
    val returnTo = existing.fold(state.persisted.focus)(_.targetFocus)
    (menuFor(title, returnTo), MenuBarSurfaceComposition.titleRect(bar.titles, title, rect)) match
      case (Some(menu), Some(at)) =>
        val surface = UiSurface(
          DropdownId,
          SurfaceContent.ContextMenu(menu),
          SurfacePresentation.Floating(None, SurfacePlacement.UnderTitle(at.x))
        )
        val others = state.runtime.uiSurfaces.filterNot(_.id == DropdownId)
        val placed =
          state.copy(runtime = state.runtime.copy(uiSurfaces = others :+ surface, menuBar = bar.opened(title)))
        if existing.isDefined then placed else placed.pushFocus(Focus.Surface(DropdownId))
      case _ => state

  private def openMenu(state: AppState): Option[ContextMenu] =
    state.contextMenuSurface.map(_.content).collect { case SurfaceContent.ContextMenu(menu) => menu }

  private def barRect(state: AppState): Option[LayoutRect] =
    state.runtime.viewportSize.flatMap(LayoutEngine.calculateLayoutWithUI(state, _).menuBarRect)

  private def titleAt(bar: MenuBarState, rect: LayoutRect, col: Int, row: Int): Option[Int] =
    MenuBarSurfaceComposition
      .forTitles(bar.titles, bar.open, rect)
      .hitAt(col + 0.5, row + 0.5)
      .flatMap(hit => MenuBarSurfaceComposition.titleIndexOf(hit.focusId))
