package com.serenity.state.models

import com.serenity.command.menu.MenuMnemonics

/** The context menus open now, outermost first: a menu, then each submenu opened from the one before it, beside the row
  * that opened it. The last is the leaf, which has the keyboard.
  */
object ContextMenuChain:

  val RootId: SurfaceId = SurfaceId("context-menu")

  def idAt(depth: Int): SurfaceId = if depth == 0 then RootId else SurfaceId(s"${RootId.value}/$depth")

  def of(state: AppState): List[(UiSurface, ContextMenu)] =
    Iterator
      .from(0)
      .map(depth => state.surfaceById(idAt(depth)).flatMap(surface => menuOf(surface).map(surface -> _)))
      .takeWhile(_.isDefined)
      .flatten
      .toList

  def isChainSurface(surface: UiSurface): Boolean = menuOf(surface).isDefined

  /** The leaf with `update` applied, for moving its highlight. */
  def updatedLeaf(state: AppState)(update: ContextMenu => ContextMenu): AppState =
    of(state).lastOption.fold(state)((surface, menu) => replaced(state, surface.id, update(menu)))

  /** The submenu of the leaf's highlighted row opened beside it, focused, with its first choosable item highlighted. */
  def openedFromLeaf(state: AppState): Option[AppState] =
    val chain = of(state)
    for
      (_, menu) <- chain.lastOption
      item      <- menu.selectedItem.filter(_.enabled)
      items <- item.action match
        case ContextMenuAction.Open(items) => Some(items)
        case _                             => None
    yield
      val plain = ContextMenu(item.label, menu.targetFocus, items, clicked = menu.clicked)
      val child = if isFromMenuBar(chain) then lettered(plain) else plain
      val shown = child.withSelectedIndex(child.items.indexWhere(_.enabled).max(0))
      val surface = UiSurface(
        idAt(chain.size),
        SurfaceContent.ContextMenu(shown),
        SurfacePresentation.Floating(None, SurfacePlacement.BesideRow(menu.selectedIndex))
      )
      state
        .copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces :+ surface))
        .pushFocus(Focus.Surface(surface.id))

  /** The leaf closed, focus going back to the menu it opened from; with no submenu open, the menu itself closed. */
  def closingLeaf(state: AppState): AppState =
    of(state).reverse match
      case (leaf, _) :: _ :: _ =>
        state
          .copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == leaf.id)))
          .popFocus
      case _ => state.withoutContextMenu

  /** The menu at `depth` scrolled to its item `index`, which takes the highlight, and every submenu past it closed. */
  def scrolledTo(state: AppState, depth: Int, index: Int): AppState =
    updatedLeaf(closingTo(state, depth + 1))(_.withSelectedIndex(index))

  /** Every submenu closed, leaving the outermost menu open and focused. */
  def closingSubmenus(state: AppState): AppState = closingTo(state, 1)

  /** The pointer on row `index` of the menu at `depth`: the submenus past it close unless that row opened them, the row
    * takes the highlight if it can be chosen, and a submenu row opens its submenu.
    */
  def pointedAt(state: AppState, depth: Int, index: Int): AppState =
    val openedFromRow = of(state).lift(depth + 1).map(_._1.presentation).collect {
      case SurfacePresentation.Floating(_, SurfacePlacement.BesideRow(row)) => row
    }
    if openedFromRow.contains(index) then state
    else
      val trimmed = closingTo(state, depth + 1)
      if !of(trimmed).lift(depth).exists(_._2.items.lift(index).exists(_.enabled)) then trimmed
      else
        val onRow = updatedLeaf(trimmed)(_.pointedAt(index))
        openedFromLeaf(onRow).getOrElse(onRow)

  private def closingTo(state: AppState, size: Int): AppState =
    if of(state).size <= size then state else closingTo(closingLeaf(state), size)

  // Pressed with the submenu open and no Alt, so the keymap leaves every letter free, as in the Swing menu bar.
  def lettered(menu: ContextMenu): ContextMenu =
    menu.copy(items =
      menu.items
        .zip(MenuMnemonics.assign(menu.items.map(_.label), avoid = Set.empty))
        .map((item, letter) => item.copy(mnemonic = letter.map(_.index)))
    )

  private def isFromMenuBar(chain: List[(UiSurface, ContextMenu)]): Boolean =
    chain.headOption.map(_._1.presentation).exists {
      case SurfacePresentation.Floating(_, SurfacePlacement.UnderTitle(_)) => true
      case _                                                               => false
    }

  private def menuOf(surface: UiSurface): Option[ContextMenu] =
    surface.content match
      case SurfaceContent.ContextMenu(menu) => Some(menu)
      case _                                => None

  private def replaced(state: AppState, id: SurfaceId, menu: ContextMenu): AppState =
    state.copy(runtime =
      state.runtime.copy(uiSurfaces =
        state.runtime.uiSurfaces.map(surface =>
          if surface.id == id then surface.copy(content = SurfaceContent.ContextMenu(menu)) else surface
        )
      )
    )
