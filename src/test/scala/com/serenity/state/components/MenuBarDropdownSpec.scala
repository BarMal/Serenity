package com.serenity.state.components

import com.serenity.keystroke.events.{MoveDown, MoveLeft, MoveRight}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MenuBarDropdownSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val titles = List("File", "Edit", "View")
  private val editor = Focus.EditorPane(PaneId(0))

  private def openedOn(title: Int): AppState =
    val base  = AppState.initial
    val menus = titles.toVector.map(name => ContextMenu(name, editor, Nil))
    val withBar = base.copy(runtime =
      base.runtime.copy(
        viewportSize = Some(ViewportSize(80, 24)),
        menuBar = MenuBarState(MenuBarState.Presence.Always, titles = titles).withMenus(menus)
      )
    )
    MenuBarDropdown.opened(withBar, title)

  private def openTitle(state: Option[AppState]) = state.flatMap(_.runtime.menuBar.open)

  "Left and Right in a menu bar's menu" should "open the menu of the title beside it, wrapping at the ends" in {
    openTitle(MenuBarDropdown.switched(MoveRight, openedOn(1))) shouldBe Some(2)
    openTitle(MenuBarDropdown.switched(MoveLeft, openedOn(1))) shouldBe Some(0)
    openTitle(MenuBarDropdown.switched(MoveRight, openedOn(2))) shouldBe Some(0)
    openTitle(MenuBarDropdown.switched(MoveLeft, openedOn(0))) shouldBe Some(2)
  }

  they should "keep the menu open titled after its title, still handing focus back to where it was" in {
    val switched = MenuBarDropdown.switched(MoveRight, openedOn(0)).getOrElse(fail("expected a switch"))
    switched.contextMenuSurface.map(_.content) shouldBe Some(
      SurfaceContent.ContextMenu(ContextMenu("Edit", editor, Nil))
    )
    switched.withoutContextMenu.persisted.focus shouldBe AppState.initial.persisted.focus
  }

  they should "leave other keys to the menu itself" in {
    MenuBarDropdown.switched(MoveDown, openedOn(1)) shouldBe None
  }

  "Left and Right in the editor's own context menu" should "do nothing of the menu bar's" in {
    MenuBarDropdown.switched(MoveRight, AppState.initial) shouldBe None
  }

  "A menu bar's menu through its keys" should "switch on Right, as the context menu's own keys" in {
    val result = ContextMenuComponent().processEvent(MoveRight, openedOn(0))
    result match
      case ComponentResult.StateChange(update) => update(openedOn(0)).runtime.menuBar.open shouldBe Some(1)
      case other                               => fail(s"expected a switch, got $other")
  }

  "A menu bar's menu as it opens" should "give each of its items its own letter, chosen without Alt" in {
    val items = List("Undo", "Redo", "Cut", "Copy", "Paste").map(label =>
      ContextMenuItem(label.toLowerCase, label, ContextMenuAction.Inert)
    )
    val base = AppState.initial
    val withBar = base.copy(runtime =
      base.runtime.copy(
        viewportSize = Some(ViewportSize(80, 24)),
        menuBar = MenuBarState(MenuBarState.Presence.Always, titles = titles)
          .withMenus(titles.toVector.map(name => ContextMenu(name, editor, items)))
      )
    )
    val opened  = MenuBarDropdown.opened(withBar, 1)
    val shown   = opened.contextMenuSurface.map(_.content).collect { case SurfaceContent.ContextMenu(menu) => menu }
    val letters = shown.toList.flatMap(_.items).map(item => item.mnemonic.map(at => item.label(at)))
    letters shouldBe List(Some('U'), Some('R'), Some('C'), Some('o'), Some('P'))
    opened.runtime.menuBar.menus.flatMap(_.items).flatMap(_.mnemonic) shouldBe Vector.empty
  }
