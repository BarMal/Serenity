package com.serenity.state.manager

import com.serenity.command.CommandRegistry
import com.serenity.config.{AppMode, MenuBarMode}
import com.serenity.keystroke.events.MenuBarDrawnInApp
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.AppEventReducer
import com.serenity.state.undo.UndoState
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A window that draws its own menu bar says so once; the bar then follows `ui.menu_bar`, and its titles follow the
  * editing context as each commit settles.
  */
class MenuBarTitlesSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private def withMode(mode: MenuBarMode): AppState =
    val base = AppState.initial
    base.copy(persisted = base.persisted.copy(config = base.persisted.config.withMenuBarMode(mode)))

  private def drawn(state: AppState): AppState =
    AppEventReducer.reduce(MenuBarDrawnInApp, state, CommandRegistry.withToggleUI).state

  private def settled(previous: AppState, next: AppState): AppState =
    MenuBarTitles.settled(previous, Model(next, UndoState())).app

  "A window that draws its own menu bar" should "show the bar as ui.menu_bar says" in {
    drawn(withMode(MenuBarMode.Alt)).runtime.menuBar.presence shouldBe MenuBarState.Presence.OnAlt
    drawn(withMode(MenuBarMode.Visible)).runtime.menuBar.presence shouldBe MenuBarState.Presence.Always
    drawn(withMode(MenuBarMode.Hidden)).runtime.menuBar.presence shouldBe MenuBarState.Presence.Absent
  }

  "The commit that shows the bar" should "give it the titles of the menus the editing context offers" in {
    val before = withMode(MenuBarMode.Visible)
    settled(before, drawn(before)).runtime.menuBar.titles shouldBe MenuBarCatalog.forThisOs.titles(before)
  }

  "A commit that changes the editing mode" should "make the titles again for the new mode" in {
    val shown = withMode(MenuBarMode.Visible).pipe(drawn)
    val stale = shown.copy(runtime = shown.runtime.copy(menuBar = shown.runtime.menuBar.copy(titles = List("Stale"))))
    val prose = stale.copy(persisted = stale.persisted.copy(config = stale.persisted.config.withAppMode(AppMode.Prose)))
    settled(stale, prose).runtime.menuBar.titles shouldBe MenuBarCatalog.forThisOs.titles(prose)
  }

  "A commit that leaves the mode as it was" should "leave the titles alone" in {
    val shown = withMode(MenuBarMode.Visible).pipe(drawn)
    val stale = shown.copy(runtime = shown.runtime.copy(menuBar = shown.runtime.menuBar.copy(titles = List("Stale"))))
    settled(stale, stale).runtime.menuBar.titles shouldBe List("Stale")
  }

  "A window with no bar of its own" should "get no titles" in {
    val plain = withMode(MenuBarMode.Visible)
    val prose = plain.copy(persisted = plain.persisted.copy(config = plain.persisted.config.withAppMode(AppMode.Prose)))
    settled(plain, prose).runtime.menuBar shouldBe MenuBarState.Off
  }

  extension (state: AppState) private def pipe(f: AppState => AppState): AppState = f(state)
