package com.serenity.state.manager

import com.serenity.command.menu.{
  MenuAccelerators,
  MenuBarItem,
  MenuBarItems,
  MenuDispatch,
  MenuMnemonics,
  MenuModel,
  MenuSpec,
  ResolvedMenu
}
import com.serenity.command.{CommandRegistry, FileFinderCommands}
import com.serenity.config.HotkeyOverrides
import com.serenity.state.components.ContextMenuChoice
import com.serenity.state.models.{AppState, ContextMenu, ContextMenuAction, ContextMenuItem, Focus}

/** The in-app menu bar's menus (#2380): `spec` resolved against what the editing context offers, each menu opened as a
  * context menu whose rows come from [[MenuBarItems]].
  */
final private[serenity] case class MenuBarCatalog(spec: MenuSpec, registry: CommandRegistry, osName: String):

  def titles(app: AppState): List[String] = resolved(app).map(_.title.text)

  /** The menus as `model` has them, its undo and redo included. */
  def menusOf(model: Model): MenuBarMouseHitTesting.MenuFor =
    (title, focus) => dropdown(model.app, title, focus, model.undo.canUndo, model.undo.canRedo)

  /** `focus` is where focus goes back to when the menu closes. */
  def dropdown(app: AppState, title: Int, focus: Focus, canUndo: Boolean, canRedo: Boolean): Option[ContextMenu] =
    resolved(app).lift(title).map { menu =>
      val keys  = MenuAccelerators.of(app.persisted.config.inputConfig.hotkeyConfig)
      val items = MenuBarItems.of(menu, app, registry, canUndo, canRedo, keys, osName).zipWithIndex.map(contextItem)
      val shown = ContextMenu(menu.title.text, focus, lettered(items))
      shown.copy(selectedIndex = ContextMenuChoice.nearestEnabled(shown, 0, 1))
    }

  private def resolved(app: AppState): List[ResolvedMenu] =
    MenuModel.resolve(spec, registry, app.editingContext.mode, app.editingContext.shell)

  // Pressed with its menu open and no Alt, so the keymap leaves every letter free, as in the Swing menu bar.
  private def lettered(items: List[ContextMenuItem]): List[ContextMenuItem] =
    items
      .zip(MenuMnemonics.assign(items.map(_.label), avoid = Set.empty))
      .map((item, letter) => item.copy(mnemonic = letter.map(_.index)))

  private def contextItem(item: MenuBarItem, index: Int): ContextMenuItem =
    val (id, action) = item.action match
      case MenuBarItem.Action.Run(command) => command.name -> ContextMenuAction.Run(command)
      case MenuBarItem.Action.Choose(MenuDispatch.Choice.Buffer(bufferId)) =>
        s"document-${bufferId.value}" -> ContextMenuAction.SwitchTo(bufferId)
      case MenuBarItem.Action.Choose(MenuDispatch.Choice.RecentFile(path)) =>
        s"recent-file-$index" -> ContextMenuAction.Run(FileFinderCommands.openFile(path))
      case MenuBarItem.Action.Choose(MenuDispatch.Choice.RecentFolder(path)) =>
        s"recent-folder-$index" -> ContextMenuAction.Run(FileFinderCommands.openFolder(path))
      case MenuBarItem.Action.Nothing => s"note-$index" -> ContextMenuAction.Inert
    ContextMenuItem(id, item.label, action, item.startsGroup, item.accelerator, item.enabled, item.checked)

private[serenity] object MenuBarCatalog:

  lazy val forThisOs: MenuBarCatalog =
    val osName = HotkeyOverrides.runningOs
    MenuBarCatalog(MenuSpec.forOs(osName), CommandRegistry.withToggleUI, osName)
