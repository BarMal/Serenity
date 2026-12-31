package com.serenity.state.models

import com.serenity.command.CommandRegistry
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.{GlobalAppEvent, TitleBarDrawnInApp, WindowMaximized}
import com.serenity.rope.Balance
import com.serenity.state.reducers.AppEventReducer
import com.serenity.ui.layout.{ChromeFrame, ChromeLayoutMemo, LayoutEngine, LayoutRect, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A window that leaves its title bar to the application says so once, and says when it is maximised or restored; the
  * bar takes the window's top row, the one the menu bar shares with it.
  */
class TitleBarStateSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(100, 30)

  private def reduced(event: GlobalAppEvent, state: AppState): AppState =
    AppEventReducer.reduce(event, state, CommandRegistry.withToggleUI).state

  private def withMenuBar(state: AppState, bar: MenuBarState): AppState =
    state.copy(runtime = state.runtime.copy(menuBar = bar))

  "A window that draws no title bar of its own" should "have none drawn in the app until it says so" in {
    AppState.empty.runtime.titleBar shouldBe TitleBarState()
    reduced(TitleBarDrawnInApp, AppState.empty).runtime.titleBar.drawn shouldBe true
  }

  "The title bar" should "follow the window being maximised and restored" in {
    val drawn     = reduced(TitleBarDrawnInApp, AppState.empty)
    val maximised = reduced(WindowMaximized(true), drawn)
    maximised.runtime.titleBar shouldBe TitleBarState(drawn = true, maximized = true)
    reduced(WindowMaximized(false), maximised).runtime.titleBar shouldBe TitleBarState(drawn = true)
  }

  it should "take the window's top row even while a menu bar shown by Alt is hidden" in {
    val hiddenMenu = withMenuBar(AppState.empty, MenuBarState(MenuBarState.Presence.OnAlt))
    ChromeFrame.of(hiddenMenu, viewport).menuBarRect shouldBe None
    ChromeFrame.of(reduced(TitleBarDrawnInApp, hiddenMenu), viewport).menuBarRect shouldBe
      Some(LayoutRect(0, 0, 100, 1))
  }

  it should "share that one row with a menu bar that is shown" in {
    val shownMenu = withMenuBar(AppState.empty, MenuBarState(MenuBarState.Presence.Always))
    ChromeFrame.of(reduced(TitleBarDrawnInApp, shownMenu), viewport).menuBarRect shouldBe
      Some(LayoutRect(0, 0, 100, 1))
  }

  "The remembered window layout" should "be laid out again once the window leaves its title bar to the app" in {
    val memo   = new ChromeLayoutMemo()
    val before = AppState.initial(AppConfig.default.withLineNumbers(false))
    val after  = reduced(TitleBarDrawnInApp, before)
    def layoutOf(state: AppState) =
      memo.layoutFor(state, viewport, 0.0)(LayoutEngine.calculateLayoutWithUIUncached(state, viewport, 0.0))
    layoutOf(before).menuBarRect shouldBe None
    layoutOf(after).menuBarRect shouldBe Some(LayoutRect(0, 0, 100, 1))
  }
