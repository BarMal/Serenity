package com.serenity.state.manager

import com.serenity.command.CommandRegistry
import com.serenity.keystroke.events.MenuBarAltTapped
import com.serenity.rope.Balance
import com.serenity.state.components.MenuBarDropdown
import com.serenity.state.models.*
import com.serenity.state.reducers.AppEventReducer
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MenuBarAltTapSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val titles = List("File", "Edit", "View")

  private def withBar(presence: MenuBarState.Presence): AppState =
    val base = AppState.initial
    base.copy(runtime =
      base.runtime.copy(viewportSize = Some(ViewportSize(80, 24)), menuBar = MenuBarState(presence, titles = titles))
    )

  private val menuFor: MenuBarMouseHitTesting.MenuFor = (title, focus) => Some(ContextMenu(titles(title), focus, Nil))

  private def tapped(state: AppState): AppState = MenuBarAltTap.tapped(state, menuFor)

  private def openMenu(state: AppState): Option[ContextMenu] =
    state.contextMenuSurface.map(_.content).collect { case SurfaceContent.ContextMenu(menu) => menu }

  private val editorFocus = AppState.initial.persisted.focus

  "A tap of Alt with the bar hidden until Alt" should "show the bar with its first menu open and focused" in {
    val after = tapped(withBar(MenuBarState.Presence.OnAlt))
    after.runtime.menuBar.shown shouldBe true
    after.runtime.menuBar.open shouldBe Some(0)
    openMenu(after).map(_.title) shouldBe Some("File")
    after.persisted.focus shouldBe Focus.Surface(MenuBarDropdown.Id)
  }

  "A second tap of Alt" should "close the menu, hide the bar and give focus back" in {
    val after = tapped(tapped(withBar(MenuBarState.Presence.OnAlt)))
    after.runtime.menuBar.shown shouldBe false
    after.runtime.menuBar.open shouldBe None
    openMenu(after) shouldBe None
    after.persisted.focus shouldBe editorFocus
  }

  "A tap of Alt with the bar always shown" should "open the first menu, and the next tap close it with the bar kept" in {
    val opened = tapped(withBar(MenuBarState.Presence.Always))
    opened.runtime.menuBar.open shouldBe Some(0)
    val closed = tapped(opened)
    closed.runtime.menuBar.open shouldBe None
    closed.runtime.menuBar.shown shouldBe true
  }

  "A tap of Alt with no bar drawn in the window" should "change nothing" in {
    val absent = withBar(MenuBarState.Presence.Absent)
    tapped(absent) shouldBe absent
  }

  "A tap of Alt with nothing to put in the first menu" should "leave the bar hidden" in {
    val hidden = withBar(MenuBarState.Presence.OnAlt)
    MenuBarAltTap.tapped(hidden, (_, _) => None) shouldBe hidden
  }

  "A tap of Alt over an open context menu" should "replace it with the first menu, made for the editor's focus" in {
    val base       = withBar(MenuBarState.Presence.OnAlt)
    val contextual = ContextMenu("Spelling", editorFocus, Nil)
    val surface = UiSurface(
      MenuBarDropdown.Id,
      SurfaceContent.ContextMenu(contextual),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    val withContext =
      base
        .copy(runtime = base.runtime.copy(uiSurfaces = base.runtime.uiSurfaces :+ surface))
        .pushFocus(Focus.Surface(surface.id))
    val seen = List.newBuilder[Focus]
    val after = MenuBarAltTap.tapped(
      withContext,
      (title, focus) =>
        seen += focus
        menuFor(title, focus)
    )
    openMenu(after).map(_.title) shouldBe Some("File")
    seen.result().distinct shouldBe List(editorFocus)
    tapped(after).persisted.focus shouldBe editorFocus
  }

  "The reducer, which has no model to make menus from," should "close an open menu on a tap and open none" in {
    val hidden = withBar(MenuBarState.Presence.OnAlt)
    val open   = tapped(hidden)
    AppEventReducer
      .reduce(MenuBarAltTapped, open, CommandRegistry.withToggleUI)
      .state
      .runtime
      .menuBar
      .open shouldBe None
    AppEventReducer.reduce(MenuBarAltTapped, hidden, CommandRegistry.withToggleUI).state shouldBe hidden
  }
