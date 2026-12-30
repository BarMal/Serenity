package com.serenity.command.menu

import com.serenity.command.{CommandId, CommandRegistry}
import com.serenity.config.{AppMode, HotkeyConfig}
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Shell}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MenuBarItemsSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val registry = CommandRegistry.withToggleUI

  private def command(name: String) = registry.findCommand(name).getOrElse(fail(s"no command $name"))

  private def itemsOf(spec: MenuSpec, app: AppState = AppState.initial, canUndo: Boolean = true): List[MenuBarItem] =
    val menu = MenuModel.resolve(spec, registry, AppMode.Code, Shell.Gui).headOrFail
    MenuBarItems.of(menu, app, registry, canUndo, canRedo = true, Map.empty, osName = "Linux")

  extension (menus: List[ResolvedMenu])
    private def headOrFail: ResolvedMenu = menus.headOption.getOrElse(fail("no menu"))

  private def spec(entries: MenuEntry*) = MenuSpec(List(MenuTitle.Edit -> entries.toList))

  "A menu bar's menu" should "list its commands by their own labels, running each" in {
    itemsOf(spec(MenuEntry.Item(CommandId("undo")), MenuEntry.Item(CommandId("redo")))).map(i =>
      (i.label, i.action)
    ) shouldBe
      List(
        command("undo").label -> MenuBarItem.Action.Run(command("undo")),
        command("redo").label -> MenuBarItem.Action.Run(command("redo"))
      )
  }

  it should "start a group at the item after each separator" in {
    val items =
      itemsOf(spec(MenuEntry.Item(CommandId("undo")), MenuEntry.Separator, MenuEntry.Item(CommandId("redo"))))
    items.map(_.startsGroup) shouldBe List(false, true)
  }

  it should "show a command that cannot run now as disabled" in {
    itemsOf(spec(MenuEntry.Item(CommandId("undo"))), canUndo = false).map(_.enabled) shouldBe List(false)
  }

  it should "show each command's key as the keymap has it" in {
    val keys  = MenuAccelerators.of(HotkeyConfig.forOs("Linux"))
    val menu  = MenuModel.resolve(spec(MenuEntry.Item(CommandId("undo"))), registry, AppMode.Code, Shell.Gui).head
    val shown = MenuBarItems.of(menu, AppState.initial, registry, true, true, keys, osName = "Linux")
    shown.map(_.accelerator) shouldBe List(keys.get(CommandId("undo")).map(com.serenity.config.label(_)("Linux")))
    shown.head.accelerator should not be empty
  }

  it should "list the open documents in place, the active one checked, each choosing its buffer" in {
    val items = itemsOf(MenuSpec(List(MenuTitle.Window -> List(MenuEntry.Dynamic(DynamicSource.OpenBuffers)))))
    items should not be empty
    items.map(_.action).foreach(_ shouldBe a[MenuBarItem.Action.Choose])
    items.flatMap(_.checked) should contain(true)
  }

  it should "give a submenu one row, titled after it, opening its own items" in {
    val nested = MenuEntry.Submenu(MenuTitle.Session, List(MenuEntry.Item(CommandId("undo"))))
    itemsOf(spec(MenuEntry.Item(CommandId("redo")), nested)).map(item => (item.label, item.action)) shouldBe List(
      command("redo").label -> MenuBarItem.Action.Run(command("redo")),
      "Session"             -> MenuBarItem.Action.Open(List(itemsOf(spec(MenuEntry.Item(CommandId("undo")))).head))
    )
  }

  it should "give a section the shell nests under a title, such as Open Recent, a submenu row" in {
    val recent = itemsOf(spec(MenuEntry.Dynamic(DynamicSource.RecentFiles)))
    recent.map(_.label) shouldBe List(DynamicMenu.OpenRecentTitle)
    recent.head.action match
      case MenuBarItem.Action.Open(items) =>
        items.map(_.action) shouldBe List(MenuBarItem.Action.Nothing)
        items.map(_.enabled) shouldBe List(false)
      case other => fail(s"expected a submenu row, got $other")
  }
