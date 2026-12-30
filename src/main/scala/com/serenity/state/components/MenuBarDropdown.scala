package com.serenity.state.components

import com.serenity.command.menu.MenuMnemonics
import com.serenity.keystroke.events.{Event, MoveLeft, MoveRight}
import com.serenity.state.models.*
import com.serenity.ui.layout.{LayoutEngine, MenuBarSurfaceComposition}

/** A menu bar title's menu, open under the title as the one context menu there is. */
object MenuBarDropdown:

  val Id: SurfaceId = SurfaceId("context-menu")

  /** `title`'s menu, from the bar's `menus`, open under it in place of any menu open now. Focus goes back on close to
    * where it was before the first of them opened.
    */
  def opened(state: AppState, title: Int): AppState =
    val bar      = state.runtime.menuBar
    val existing = state.contextMenuSurface.map(_.content).collect { case SurfaceContent.ContextMenu(menu) => menu }
    val returnTo = existing.fold(state.persisted.focus)(_.targetFocus)
    val placed = for
      menu     <- bar.menus.lift(title)
      viewport <- state.runtime.viewportSize
      rect     <- LayoutEngine.calculateLayoutWithUI(state, viewport).menuBarRect
      at       <- MenuBarSurfaceComposition.titleRect(bar.titles, title, rect)
    yield
      val surface = UiSurface(
        Id,
        SurfaceContent.ContextMenu(lettered(menu).copy(targetFocus = returnTo)),
        SurfacePresentation.Floating(None, SurfacePlacement.UnderTitle(at.x))
      )
      val others = state.runtime.uiSurfaces.filterNot(_.id == Id)
      val shown  = state.copy(runtime = state.runtime.copy(uiSurfaces = others :+ surface, menuBar = bar.opened(title)))
      if existing.isDefined then shown else shown.pushFocus(Focus.Surface(Id))
    placed.getOrElse(state)

  // Only the menu opening gets its letters; they are pressed with it open and no Alt, so the keymap leaves every letter
  // free, as in the Swing menu bar.
  private def lettered(menu: ContextMenu): ContextMenu =
    menu.copy(items =
      menu.items
        .zip(MenuMnemonics.assign(menu.items.map(_.label), avoid = Set.empty))
        .map((item, letter) => item.copy(mnemonic = letter.map(_.index)))
    )

  /** Left and Right open the menu of the title beside the open one, wrapping at the ends, as in any menu bar. */
  def switched(event: Event, state: AppState): Option[AppState] =
    val bar = state.runtime.menuBar
    for
      open <- bar.open
      step <- event match
        case MoveLeft  => Some(-1)
        case MoveRight => Some(1)
        case _         => None
      if bar.menus.nonEmpty
    yield opened(state, Math.floorMod(open + step, bar.menus.size))
