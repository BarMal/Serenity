package com.serenity.state.models

import com.serenity.rope.Balance
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ContextMenuChainSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val editor = Focus.EditorPane(PaneId(0))

  private val session = List(
    ContextMenuItem("save-session", "Save Session", ContextMenuAction.Inert, enabled = false),
    ContextMenuItem("open-session", "Open Session", ContextMenuAction.Inert)
  )

  private val fileMenu = ContextMenu(
    "File",
    editor,
    List(
      ContextMenuItem("new", "New", ContextMenuAction.Inert),
      ContextMenuItem("session", "Session", ContextMenuAction.Open(session))
    ),
    selectedIndex = 1
  )

  private val rootOpen: AppState =
    val base = AppState.initial
    val root = UiSurface(
      ContextMenuChain.RootId,
      SurfaceContent.ContextMenu(fileMenu),
      SurfacePresentation.Floating(None, SurfacePlacement.UnderTitle(0))
    )
    base
      .copy(runtime = base.runtime.copy(viewportSize = Some(ViewportSize(80, 24)), uiSurfaces = List(root)))
      .pushFocus(Focus.Surface(ContextMenuChain.RootId))

  private def menusOf(state: AppState): List[String] = ContextMenuChain.of(state).map(_._2.title)

  private val childOpen = ContextMenuChain.openedFromLeaf(rootOpen).getOrElse(fail("expected the submenu to open"))

  "The context menu chain" should "be the root menu alone, with the root as the leaf" in {
    menusOf(rootOpen) shouldBe List("File")
    rootOpen.contextMenuSurface.map(_.id) shouldBe Some(ContextMenuChain.RootId)
  }

  "Opening the highlighted submenu row" should "add its menu beside that row, focused, as the leaf" in {
    menusOf(childOpen) shouldBe List("File", "Session")
    val child = childOpen.contextMenuSurface.getOrElse(fail("expected a leaf"))
    child.id shouldBe ContextMenuChain.idAt(1)
    child.presentation shouldBe SurfacePresentation.Floating(
      None,
      SurfacePlacement.BesideRow(ContextMenuChain.RootId, 1)
    )
    childOpen.persisted.focus shouldBe Focus.Surface(ContextMenuChain.idAt(1))
  }

  it should "highlight the submenu's first item that can be chosen, and give its items letters" in {
    val leaf = ContextMenuChain.of(childOpen).last._2
    leaf.selectedIndex shouldBe 1
    leaf.items.map(_.mnemonic) shouldBe List(Some(0), Some(0))
    leaf.targetFocus shouldBe editor
  }

  it should "open nothing from a row that is not a submenu" in {
    val onNew = ContextMenuChain.updatedLeaf(rootOpen)(_.withSelectedIndex(0))
    ContextMenuChain.openedFromLeaf(onNew) shouldBe None
  }

  "Closing the leaf" should "close only the submenu, focus going back to the menu it opened from" in {
    val closed = ContextMenuChain.closingLeaf(childOpen)
    menusOf(closed) shouldBe List("File")
    closed.persisted.focus shouldBe Focus.Surface(ContextMenuChain.RootId)
  }

  it should "close the menu itself when it is the only one, as closing the menu does" in {
    ContextMenuChain.closingLeaf(rootOpen) shouldBe rootOpen.withoutContextMenu
  }

  "Closing the context menu" should "close the whole chain at once, focus going back to what the root opened over" in {
    val closed = childOpen.withoutContextMenu
    menusOf(closed) shouldBe Nil
    closed.persisted.focus shouldBe editor
  }
