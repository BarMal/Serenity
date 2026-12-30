package com.serenity

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.accessibility.AccessibilitySnapshot
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SubmenuAccessibilitySpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  "A submenu row" should "say it opens a menu of its own, and whether that menu is open" in {
    val session = ContextMenuItem(
      "session",
      "Session",
      ContextMenuAction.Open(
        List(
          ContextMenuItem("save", "Save Session", ContextMenuAction.Inert)
        )
      )
    )
    val menu = ContextMenu(
      "File",
      Focus.EditorPane(PaneId(0)),
      List(ContextMenuItem("new", "New", ContextMenuAction.Inert), session),
      1
    )
    val initialState = AppState.initial(ChromeOn.config)
    val closed = initialState.copy(runtime =
      initialState.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            ContextMenuChain.RootId,
            SurfaceContent.ContextMenu(menu),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    def expandedIn(state: AppState) =
      AccessibilitySnapshot
        .from(state, ViewportSize(60, 16))
        .nodes
        .filter(_.id.startsWith("surface:context-menu/item:"))
        .map(node => node.name -> node.expanded)
    expandedIn(closed) shouldBe List("New" -> None, "Session" -> Some(false))
    val open = ContextMenuChain.openedFromLeaf(closed).getOrElse(fail("expected the submenu"))
    expandedIn(open) shouldBe List("New" -> None, "Session" -> Some(true))
  }
