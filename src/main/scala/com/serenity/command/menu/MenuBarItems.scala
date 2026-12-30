package com.serenity.command.menu

import com.serenity.command.{Command, CommandId, CommandRegistry}
import com.serenity.config.{HotkeyTrigger, label}
import com.serenity.state.models.AppState

/** A row of an in-app menu bar's menu (#2380): what it says, what choosing it does, and how it looks. */
final case class MenuBarItem(
    label: String,
    action: MenuBarItem.Action,
    accelerator: Option[String] = None,
    enabled: Boolean = true,
    checked: Option[Boolean] = None,
    startsGroup: Boolean = false
)

object MenuBarItem:

  enum Action:
    case Run(command: Command)
    // A submenu: these rows open beside this one.
    case Open(items: List[MenuBarItem])
    case Choose(choice: MenuDispatch.Choice)
    // A row that says something and does nothing, such as "(No recent files)".
    case Nothing

/** Turns a resolved menu into the rows its dropdown shows. A separator starts a group at the row after it.
  *
  * What nests in a submenu (a `Submenu`, or a dynamic section with a submenu title such as Open Recent) becomes one row
  * that opens those rows beside it.
  */
object MenuBarItems:

  def of(
    menu: ResolvedMenu,
    app: AppState,
    registry: CommandRegistry,
    canUndo: Boolean,
    canRedo: Boolean,
    accelerators: Map[CommandId, HotkeyTrigger],
    osName: String
  ): List[MenuBarItem] =
    def run(command: Command): MenuBarItem =
      val state = MenuItemState.of(command, app, canUndo, canRedo)
      MenuBarItem(
        label = command.label,
        action = MenuBarItem.Action.Run(command),
        accelerator = accelerators.get(CommandId(command.name)).map(_.label(osName)),
        enabled = state.enabled,
        checked = state.checked
      )
    def section(source: DynamicSource): List[Option[MenuBarItem]] =
      DynamicMenu.expand(source, app, registry).items.map {
        case DynamicMenu.Item.Run(command) => Some(run(command))
        case DynamicMenu.Item.Separator    => None
        case DynamicMenu.Item.Placeholder(text) =>
          Some(MenuBarItem(text, MenuBarItem.Action.Nothing, enabled = false))
        case choose: DynamicMenu.Item.Choose =>
          Some(MenuBarItem(choose.label, MenuBarItem.Action.Choose(choose.choice), checked = Some(choose.checked)))
      }
    def rowsOf(entries: List[ResolvedEntry]): List[Option[MenuBarItem]] = entries.flatMap {
      case ResolvedEntry.Item(command) => List(Some(run(command)))
      case ResolvedEntry.Separator     => List(None)
      case ResolvedEntry.Dynamic(source) =>
        DynamicMenu.expand(source, app, registry).submenuTitle match
          case Some(title) => List(Some(MenuBarItem(title, MenuBarItem.Action.Open(grouped(section(source))))))
          case None        => section(source)
      case ResolvedEntry.Submenu(title, entries) =>
        List(Some(MenuBarItem(title.text, MenuBarItem.Action.Open(grouped(rowsOf(entries))))))
      case ResolvedEntry.Platform(_) => Nil
    }
    val rows = rowsOf(menu.entries)
    grouped(rows)

  // A separator marks the next row; separators at the ends, or doubled by a section left out, mark nothing.
  private def grouped(rows: List[Option[MenuBarItem]]): List[MenuBarItem] =
    rows
      .foldLeft((List.empty[MenuBarItem], false)) {
        case ((done, _), None)             => (done, done.nonEmpty)
        case ((done, pending), Some(item)) => (item.copy(startsGroup = pending) :: done, false)
      }
      ._1
      .reverse
