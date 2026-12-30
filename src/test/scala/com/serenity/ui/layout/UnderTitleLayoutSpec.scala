package com.serenity.ui.layout

import com.serenity.command.{Command, CommandIntent, EditIntent}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A menu bar's menu opens under its title: its left edge at the title's, its top on the row below the bar. */
class UnderTitleLayoutSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val cut = Command.typed("cut", "Cut", CommandIntent.Edit(EditIntent.Cut), label = "Cut")

  private def opened(column: Int, viewport: ViewportSize = ViewportSize(80, 24)): Option[LayoutRect] =
    val menu = ContextMenu("Edit", Focus.EditorPane(PaneId(0)), List(ContextMenuItem.running("cut", "Cut", cut)))
    val surface = UiSurface(
      SurfaceId("context-menu"),
      SurfaceContent.ContextMenu(menu),
      SurfacePresentation.Floating(None, SurfacePlacement.UnderTitle(column))
    )
    val base = AppState.initial
    val state = base.copy(runtime =
      base.runtime.copy(
        uiSurfaces = List(surface),
        menuBar = MenuBarState(MenuBarState.Presence.Always, titles = List("File", "Edit")).opened(1)
      )
    )
    val layout = LayoutEngine.calculateLayoutWithUI(state, viewport)
    layout.cornerOverlayStack.collectFirst { case (SurfaceId("context-menu"), rect) => rect }

  private val width =
    ContextMenuSurfaceComposition.preferredWidth(
      ContextMenu("Edit", Focus.EditorPane(PaneId(0)), List(ContextMenuItem.running("cut", "Cut", cut)))
    ) + 2

  "A menu opened under a title" should "start at the title's column, on the row below the menu bar" in {
    val rect = opened(column = 6).getOrElse(fail("expected the menu placed"))
    (rect.x, rect.y, rect.width) shouldBe (6, 1, width)
  }

  it should "move left to stay inside the window" in {
    val rect = opened(column = 78).getOrElse(fail("expected the menu placed"))
    rect.x + rect.width shouldBe 80
  }
