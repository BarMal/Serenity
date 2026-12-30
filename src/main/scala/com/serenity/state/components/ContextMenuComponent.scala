package com.serenity.state.components

import com.serenity.keystroke.events.{Event, MoveLeft, MoveRight, PeekInputEvent}
import com.serenity.state.models.{
  AppState,
  ContextMenu,
  ContextMenuAction,
  ContextMenuChain,
  ContextMenuItem,
  SurfaceContent,
  replacedWhere
}
import com.serenity.ui.widget.{EndBehaviour, ListOutcome, SelectableList, WidgetInput}

/** Keyboard handling for a context menu: the arrows, Page Up/Down and Home/End move the highlight past disabled items,
  * Enter chooses the highlighted item and Escape closes the menu. In a menu bar's menu, Left and Right open the menu
  * beside it, and an item's underlined letter chooses it. Right or Enter on a submenu row opens its submenu, and Left
  * or Escape closes it again. Any other key is ignored rather than closing it.
  */
class ContextMenuComponent extends TypedFocusedComponent[Event]:

  protected def decodeEvent(event: Event): Option[Event] = Some(event)

  protected def processTypedEvent(event: Event, currentState: AppState): ComponentResult =
    event match
      case PeekInputEvent.Letter(char)                                          => letterEvent(char, currentState)
      case MoveRight if ContextMenuChain.openedFromLeaf(currentState).isDefined => openSubmenu
      case MoveLeft if ContextMenuChain.of(currentState).size > 1               => closeLeaf
      case _ =>
        MenuBarDropdown
          .switched(event, currentState)
          .fold(listEvent(event, currentState))(switched => ComponentResult.updateState(_ => switched))

  private def letterEvent(char: Char, currentState: AppState): ComponentResult =
    openMenu(currentState)
      .flatMap(menu => ContextMenuChoice.lettered(menu, char).map(item => chosen(menu, item, menu.items.indexOf(item))))
      .getOrElse(ComponentResult.noChange)

  private def openMenu(state: AppState): Option[ContextMenu] =
    state.contextMenuSurface.map(_.content).collect { case SurfaceContent.ContextMenu(menu) => menu }

  private val openSubmenu =
    ComponentResult.updateState(state => ContextMenuChain.openedFromLeaf(state).getOrElse(state))

  private val closeLeaf = ComponentResult.updateState(ContextMenuChain.closingLeaf)

  /** A submenu row opens its submenu, highlighted first; any other item closes every menu and does what it says. */
  private def chosen(menu: ContextMenu, item: ContextMenuItem, index: Int): ComponentResult =
    item.action match
      case ContextMenuAction.Open(_) =>
        ComponentResult.updateState(state =>
          val onRow = ContextMenuChain.updatedLeaf(state)(_.withSelectedIndex(index))
          ContextMenuChain.openedFromLeaf(onRow).getOrElse(state)
        )
      case _ => closingOn(menu, item)

  private def closingOn(menu: ContextMenu, item: ContextMenuItem): ComponentResult =
    val close = ComponentResult.updateState(ContextMenuChoice.closedOn(menu, item))
    ContextMenuChoice
      .command(item)
      .fold(close)(command => ComponentResult.composite(close, ComponentResult.executeCommand(command)))

  private def listEvent(event: Event, currentState: AppState): ComponentResult =
    (for
      input   <- WidgetInput.fromEvent(event)
      surface <- currentState.contextMenuSurface
      menu <- surface.content match
        case SurfaceContent.ContextMenu(menu) => Some(menu)
        case _                                => None
    yield
      val list = SelectableList(menu.items.toVector, Some(menu.selectedIndex), endBehaviour = EndBehaviour.Wrap)
      val (moved, outcome) = list.update(input, menu.items.size)
      outcome match
        case Some(ListOutcome.Activated(index, item)) if item.enabled => chosen(menu, item, index)
        case Some(ListOutcome.Activated(_, _))                        => ComponentResult.noChange
        case Some(ListOutcome.Dismissed)                              => closeLeaf
        case None =>
          moved.selected
            .map(index => ContextMenuChoice.nearestEnabled(menu, index, stepOf(menu.selectedIndex, index, menu)))
            .filterNot(_ == menu.selectedIndex)
            .fold(ComponentResult.noChange)(index => ComponentResult.updateState(highlighted(surface.id, menu, index)))
    ).getOrElse(ComponentResult.noChange)

  // Which way the highlight went, so a disabled item it landed on is passed in that direction; a wrap counts as on.
  private def stepOf(from: Int, to: Int, menu: ContextMenu): Int =
    val forward = Math.floorMod(to - from, menu.items.size.max(1))
    if forward <= menu.items.size / 2 then 1 else -1

  private def highlighted(surfaceId: com.serenity.state.models.SurfaceId, menu: ContextMenu, index: Int)(
    state: AppState
  ): AppState =
    state.copy(runtime =
      state.runtime.copy(uiSurfaces =
        state.runtime.uiSurfaces.replacedWhere(_.id == surfaceId)(
          _.copy(content = SurfaceContent.ContextMenu(menu.withSelectedIndex(index)))
        )
      )
    )
