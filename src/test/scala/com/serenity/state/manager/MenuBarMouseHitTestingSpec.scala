package com.serenity.state.manager

import com.serenity.keystroke.events.MouseClick
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MenuBarMouseHitTestingSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  // " File " is columns 0-5, " Edit " 6-11, " View " 12-17.
  private val titles = List("File", "Edit", "View")

  private def withBar(bar: MenuBarState): AppState =
    val base = AppState.initial
    base.copy(runtime = base.runtime.copy(viewportSize = Some(ViewportSize(80, 24)), menuBar = bar))

  private val shown = MenuBarState(MenuBarState.Presence.Always, titles = titles)

  private def clicked(state: AppState, col: Int, row: Int = 0): (Boolean, MenuBarState) =
    val (result, claimed) = MouseTransition.run(state)(MenuBarMouseHitTesting.click(MouseClick(col, row), state))
    (claimed, result.state.runtime.menuBar)

  private def hovered(state: AppState, col: Int, row: Int = 0): MenuBarState =
    MouseTransition.run(state)(MenuBarMouseHitTesting.hover(col, row, state))._1.state.runtime.menuBar

  "A click on a menu bar title" should "open that title's menu" in {
    clicked(withBar(shown), col = 7) shouldBe (true, shown.opened(1))
  }

  it should "close the menu when it is that title's own" in {
    clicked(withBar(shown.opened(1)), col = 7) shouldBe (true, shown)
  }

  it should "switch to the clicked title's menu while another is open" in {
    clicked(withBar(shown.opened(0)), col = 13) shouldBe (true, shown.opened(2))
  }

  "A click on the menu bar past its titles" should "be claimed, and close an open menu" in {
    clicked(withBar(shown.opened(0)), col = 50) shouldBe (true, shown)
  }

  "A click below the menu bar" should "be left to whatever is beneath, with the bar as it was" in {
    clicked(withBar(shown.opened(0)), col = 7, row = 5) shouldBe (false, shown.opened(0))
  }

  "A click while the menu bar is hidden" should "not be claimed" in {
    val hidden = MenuBarState(MenuBarState.Presence.OnAlt, titles = titles)
    clicked(withBar(hidden), col = 7) shouldBe (false, hidden)
  }

  "Hovering a menu bar title" should "switch to its menu while another is open" in {
    hovered(withBar(shown.opened(0)), col = 13) shouldBe shown.opened(2)
  }

  it should "open nothing while no menu is open" in {
    hovered(withBar(shown), col = 13) shouldBe shown
  }

  it should "leave the open menu as it is off the titles" in {
    hovered(withBar(shown.opened(0)), col = 50) shouldBe shown.opened(0)
  }
