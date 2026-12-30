package com.serenity.state.manager

import com.serenity.command.{Command, CommandIntent, EditIntent}
import com.serenity.keystroke.events.{MouseClick, MouseMove}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The pointer over a menu and its submenus: hovering a submenu row opens it, hovering elsewhere in the menu closes it,
  * and a click in a submenu chooses there.
  */
class SubmenuPointerSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val paste  = Command.typed("paste", "Paste", CommandIntent.Edit(EditIntent.Paste), label = "Paste")
  private val editor = Focus.EditorPane(PaneId(0))

  private val more =
    List(ContextMenuItem.running("paste", "Paste", paste), ContextMenuItem("note", "Note", ContextMenuAction.Inert))

  private val fileMenu = ContextMenu(
    "File",
    editor,
    List(
      ContextMenuItem("new", "New", ContextMenuAction.Inert),
      ContextMenuItem("more", "More", ContextMenuAction.Open(more))
    )
  )

  private val rootOpen: AppState =
    val base = AppState.initial
    val root = UiSurface(
      ContextMenuChain.RootId,
      SurfaceContent.ContextMenu(fileMenu),
      SurfacePresentation.Floating(None, SurfacePlacement.UnderTitle(0))
    )
    base
      .copy(runtime =
        base.runtime.copy(
          viewportSize = Some(ViewportSize(80, 24)),
          uiSurfaces = List(root),
          menuBar = MenuBarState(MenuBarState.Presence.Always, titles = List("File")).opened(0)
        )
      )
      .pushFocus(Focus.Surface(ContextMenuChain.RootId))

  private def rowCell(state: AppState, id: SurfaceId, row: Int): (Int, Int) =
    val frame = UiSceneSnapshot
      .from(state, ViewportSize(80, 24))
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(id))
      .map(_.frameRect)
      .getOrElse(fail(s"expected ${id.value} on screen"))
    val menu = ContextMenuChain.of(state).collectFirst { case (s, m) if s.id == id => m }.getOrElse(fail("no menu"))
    val box = ContextMenuSurfaceComposition
      .forMenu(menu, frame)
      .paintBoxes
      .find(_.focusId.contains(ContextMenuSurfaceComposition.itemFocusId(row)))
      .getOrElse(fail(s"expected row $row"))
    (box.rect.x.toInt + 1, box.rect.y.toInt)

  private def hovered(state: AppState, id: SurfaceId, row: Int): AppState =
    val (col, line) = rowCell(state, id, row)
    MouseTransition.run(state)(EditorContextMenuHitTesting.hover(MouseMove(col, line), state))._1.state

  private def menusOf(state: AppState): List[String] = ContextMenuChain.of(state).map(_._2.title)

  "Hovering a submenu row" should "open its submenu beside it" in {
    menusOf(hovered(rootOpen, ContextMenuChain.RootId, 1)) shouldBe List("File", "More")
  }

  it should "keep its submenu open when the pointer stays on it" in {
    val open = hovered(rootOpen, ContextMenuChain.RootId, 1)
    hovered(open, ContextMenuChain.RootId, 1) shouldBe open
  }

  "Hovering another row of the menu" should "close the submenu opened from it" in {
    val open = hovered(rootOpen, ContextMenuChain.RootId, 1)
    menusOf(hovered(open, ContextMenuChain.RootId, 0)) shouldBe List("File")
  }

  "Hovering a row of the submenu" should "highlight it there, leaving the submenu open" in {
    val open  = hovered(rootOpen, ContextMenuChain.RootId, 1)
    val after = hovered(open, ContextMenuChain.idAt(1), 1)
    menusOf(after) shouldBe List("File", "More")
    ContextMenuChain.of(after).last._2.selectedIndex shouldBe 1
  }

  "A click on a submenu's item" should "run it and close every menu" in {
    val open              = hovered(rootOpen, ContextMenuChain.RootId, 1)
    val (col, line)       = rowCell(open, ContextMenuChain.idAt(1), 0)
    val (result, claimed) = MouseTransition.run(open)(EditorContextMenuHitTesting.click(MouseClick(col, line), open))
    claimed shouldBe true
    menusOf(result.state) shouldBe Nil
    result.effects.collect { case com.serenity.state.reducers.AppEffect.ExecuteCommand(run) => run } shouldBe List(
      paste
    )
  }

  "A click on a submenu row" should "open its submenu, and choose nothing" in {
    val (col, line) = rowCell(rootOpen, ContextMenuChain.RootId, 1)
    val (result, claimed) =
      MouseTransition.run(rootOpen)(EditorContextMenuHitTesting.click(MouseClick(col, line), rootOpen))
    claimed shouldBe true
    menusOf(result.state) shouldBe List("File", "More")
    result.effects shouldBe Nil
  }
