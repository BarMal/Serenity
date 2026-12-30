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

  it should "give every item of a menu its own letter, chosen without Alt so the keymap does not limit it" in {
    val menu = catalog
      .dropdown(app, title = 1, focus = Focus.EditorPane(PaneId(0)), canUndo = true, canRedo = true)
      .getOrElse(fail("expected the Edit menu"))
    val letters = menu.items.flatMap(item => item.mnemonic.map(at => item.label(at).toLower))
    letters should not be empty
    letters.distinct shouldBe letters
    menu.items.find(_.id == "undo").flatMap(_.mnemonic) shouldBe Some(0)
  }
