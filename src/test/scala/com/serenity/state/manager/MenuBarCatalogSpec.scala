package com.serenity.state.manager

import com.serenity.command.CommandRegistry
import com.serenity.command.menu.{MenuSpec, MenuTitle}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MenuBarCatalogSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val catalog = MenuBarCatalog(MenuSpec.forOs("Linux"), CommandRegistry.withToggleUI, "Linux")
  private val app     = AppState.initial

  "The menu bar's catalog" should "name the menus the editing context offers, in order" in {
    catalog.titles(app) shouldBe List("File", "Edit", "View", "Window", "Help")
  }

  it should "make a title's menu a context menu, titled after it, running its commands" in {
    val menu = catalog
      .dropdown(app, title = 1, focus = Focus.EditorPane(PaneId(0)), canUndo = false, canRedo = false)
      .getOrElse(fail("expected the Edit menu"))
    menu.title shouldBe MenuTitle.Edit.text
    menu.items should not be empty
    menu.targetFocus shouldBe Focus.EditorPane(PaneId(0))
    menu.items.find(_.id == "undo").map(_.enabled) shouldBe Some(false)
  }

  it should "highlight the first item that can be chosen" in {
    val menu = catalog
      .dropdown(app, title = 1, focus = Focus.EditorPane(PaneId(0)), canUndo = false, canRedo = false)
      .getOrElse(fail("expected the Edit menu"))
    menu.items.lift(menu.selectedIndex).map(_.enabled) shouldBe Some(true)
    menu.items.take(menu.selectedIndex).map(_.enabled).distinct shouldBe List(false)
  }

  it should "have no menu for a title it does not offer" in {
    catalog.dropdown(app, title = 9, focus = Focus.EditorPane(PaneId(0)), canUndo = true, canRedo = true) shouldBe None
  }

  it should "leave the letters to the menu as it opens, so the other menus cost nothing for them" in {
    val menu = catalog
      .dropdown(app, title = 1, focus = Focus.EditorPane(PaneId(0)), canUndo = true, canRedo = true)
      .getOrElse(fail("expected the Edit menu"))
    menu.items.flatMap(_.mnemonic) shouldBe Nil
  }

  it should "give the File menu its submenus: Open Recent, Open Recent Folder and Session" in {
    val menu = catalog
      .dropdown(app, title = 0, focus = Focus.EditorPane(PaneId(0)), canUndo = true, canRedo = true)
      .getOrElse(fail("expected the File menu"))
    val submenus = menu.items.collect {
      case ContextMenuItem(_, label, ContextMenuAction.Open(items), _, _, _, _, _) =>
        label -> items.map(_.label)
    }
    submenus.map(_._1) shouldBe List("Open Recent", "Open Recent Folder", "Session")
    submenus.collectFirst { case ("Session", labels) => labels }.getOrElse(Nil) should contain("Save Session")
  }
