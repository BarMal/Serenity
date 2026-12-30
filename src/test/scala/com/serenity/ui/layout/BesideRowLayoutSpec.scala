package com.serenity.ui.layout

import com.serenity.rope.Balance
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A submenu opens beside the row that opened it: to its menu's right, or to its left where the window ends first. */
class BesideRowLayoutSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val editor = Focus.EditorPane(PaneId(0))

  private def item(label: String, action: ContextMenuAction = ContextMenuAction.Inert) =
    ContextMenuItem(label.toLowerCase, label, action)

  private val session = List("Save Session", "Open Session", "Rename Session").map(item(_))

  private val file =
    ContextMenu("File", editor, List(item("New"), item("Open"), item("Session", ContextMenuAction.Open(session))))

  private def placed(column: Int, viewport: ViewportSize = ViewportSize(80, 24)): (LayoutRect, LayoutRect) =
    val root = UiSurface(
      ContextMenuChain.RootId,
      SurfaceContent.ContextMenu(file.withSelectedIndex(2)),
      SurfacePresentation.Floating(None, SurfacePlacement.UnderTitle(column))
    )
    val base = AppState.initial
    val withRoot = base.copy(runtime =
      base.runtime.copy(
        viewportSize = Some(viewport),
        uiSurfaces = List(root),
        menuBar = MenuBarState(MenuBarState.Presence.Always, titles = List("File")).opened(0)
      )
    )
    val state  = ContextMenuChain.openedFromLeaf(withRoot).getOrElse(fail("expected the submenu to open"))
    val layout = LayoutEngine.calculateLayoutWithUI(state, viewport)
    def rectOf(id: SurfaceId) = layout.cornerOverlayStack.collectFirst { case (`id`, rect) => rect }
    (
      rectOf(ContextMenuChain.RootId).getOrElse(fail("expected the menu placed")),
      rectOf(ContextMenuChain.idAt(1)).getOrElse(fail("expected the submenu placed"))
    )

  private def rowTop(menuRect: LayoutRect, row: Int): Double =
    ContextMenuSurfaceComposition
      .forMenu(file, menuRect)
      .paintBoxes
      .find(_.focusId.contains(SurfaceFocusId(s"context-menu-item-$row")))
      .map(_.rect.y)
      .getOrElse(fail(s"expected row $row painted"))

  "A submenu" should "open to the right of its menu, its first row level with the row that opened it" in {
    val (menu, submenu) = placed(column = 0)
    submenu.x shouldBe menu.x + menu.width
    rowTop(submenu, 0) shouldBe rowTop(menu, 2)
  }

  it should "open to the left of its menu where the window ends first" in {
    val (menu, submenu) = placed(column = 70)
    submenu.x + submenu.width shouldBe menu.x
  }

  it should "move up to stay inside the window" in {
    val (_, submenu) = placed(column = 0, viewport = ViewportSize(80, 9))
    submenu.y + submenu.height should be <= 9
  }
