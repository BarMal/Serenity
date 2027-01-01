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

  private val menuFor: MenuBarMouseHitTesting.MenuFor = (title, focus) => Some(ContextMenu(titles(title), focus, Nil))

  private def clickedState(state: AppState, col: Int, row: Int = 0): (Boolean, AppState) =
    val (result, claimed) =
      MouseTransition.run(state)(MenuBarMouseHitTesting.click(MouseClick(col, row), state, menuFor))
    (claimed, result.state)

  private def clicked(state: AppState, col: Int, row: Int = 0): (Boolean, MenuBarState) =
    val (claimed, after) = clickedState(state, col, row)
    (claimed, after.runtime.menuBar.withMenus(Vector.empty))

  private def hovered(state: AppState, col: Int, row: Int = 0): MenuBarState =
    MouseTransition
      .run(state)(MenuBarMouseHitTesting.hover(col, row, state))
      ._1
      .state
      .runtime
      .menuBar
      .withMenus(Vector.empty)

  private def openedOn(title: Int): AppState =
    val base = withBar(shown)
    MenuBarMouseHitTesting.opened(base, title, menuFor)

  "A click on a menu bar title" should "open that title's menu" in {
    clicked(withBar(shown), col = 7) shouldBe (true, shown.opened(1))
  }

  it should "close the menu when it is that title's own" in {
    clicked(openedOn(1), col = 7) shouldBe (true, shown)
  }

  it should "switch to the clicked title's menu while another is open" in {
    clicked(openedOn(0), col = 13) shouldBe (true, shown.opened(2))
  }

  "A click on the menu bar past its titles" should "be claimed, and close an open menu" in {
    clicked(openedOn(0), col = 50) shouldBe (true, shown)
  }

  "A click below the menu bar" should "be left to whatever is beneath, with the bar as it was" in {
    clicked(openedOn(0), col = 7, row = 5) shouldBe (false, shown.opened(0))
  }

  "A click while the menu bar is hidden" should "not be claimed" in {
    val hidden = MenuBarState(MenuBarState.Presence.OnAlt, titles = titles)
    clicked(withBar(hidden), col = 7) shouldBe (false, hidden)
  }

  "Hovering a menu bar title" should "switch to its menu while another is open" in {
    hovered(openedOn(0), col = 13) shouldBe shown.opened(2)
  }

  it should "open nothing while no menu is open" in {
    hovered(withBar(shown), col = 13) shouldBe shown
  }

  it should "leave the open menu as it is off the titles" in {
    hovered(openedOn(0), col = 50) shouldBe shown.opened(0)
  }

  "Opening a menu bar title's menu" should "put its menu under the title, focused, handing focus back on close" in {
    val (_, after) = clickedState(withBar(shown), col = 7)
    val surface    = after.contextMenuSurface.getOrElse(fail("expected the Edit menu open"))
    surface.presentation shouldBe SurfacePresentation.Floating(None, SurfacePlacement.UnderTitle(6))
    after.persisted.focus shouldBe Focus.Surface(com.serenity.state.components.MenuBarDropdown.Id)
    after.withoutContextMenu.persisted.focus shouldBe withBar(shown).persisted.focus
  }

  "Switching to another title's menu" should "keep one menu open, still handing focus back to where it was" in {
    val (_, switched) = clickedState(openedOn(0), col = 13)
    switched.runtime.uiSurfaces.count(_.id == com.serenity.state.components.MenuBarDropdown.Id) shouldBe 1
    switched.withoutContextMenu.persisted.focus shouldBe withBar(shown).persisted.focus
  }

  // With an 80-column window the controls are the last 12 columns: Minimize 68-71, Maximize 72-75, Close 76-79.
  private def withTitleBar(bar: MenuBarState): AppState =
    val state = withBar(bar)
    state.copy(runtime = state.runtime.copy(titleBar = TitleBarState(drawn = true)))

  private def effectsOfClick(state: AppState, col: Int): (Boolean, List[com.serenity.state.reducers.AppEffect]) =
    val (result, claimed) =
      MouseTransition.run(state)(MenuBarMouseHitTesting.click(MouseClick(col, 0), state, menuFor))
    (claimed, result.effects)

  "A click on a drawn title bar's controls" should "minimise, maximise or restore the window, or close it" in {
    import com.serenity.command.WindowCommands
    import com.serenity.state.reducers.AppEffect
    val state = withTitleBar(MenuBarState(MenuBarState.Presence.OnAlt, titles = titles))
    effectsOfClick(state, 69) shouldBe (true, List(AppEffect.ExecuteCommand(WindowCommands.minimize)))
    effectsOfClick(state, 73) shouldBe (true, List(AppEffect.ExecuteCommand(WindowCommands.toggleMaximize)))
    effectsOfClick(state, 78) shouldBe (true, List(AppEffect.ExecuteCommand(WindowCommands.quit)))
  }

  "A click on a drawn title bar off its controls" should "be claimed and do nothing" in {
    val state = withTitleBar(MenuBarState(MenuBarState.Presence.OnAlt, titles = titles))
    effectsOfClick(state, 40) shouldBe (true, Nil)
  }

  "A click on a menu title in a drawn title bar" should "open that title's menu, as in a menu bar of its own" in {
    val state = withTitleBar(shown)
    clickedState(state, col = 7)._2.runtime.menuBar.open shouldBe Some(1)
  }

  "The pointer over a drawn title bar's control" should "mark that control, and leave none marked once it moves off" in {
    val state = withTitleBar(MenuBarState(MenuBarState.Presence.OnAlt, titles = titles))
    def hoveredAt(from: AppState, col: Int, row: Int) =
      MouseTransition.run(from)(MenuBarMouseHitTesting.hover(col, row, from))._1.state
    val overClose = hoveredAt(state, 78, 0)
    overClose.runtime.titleBar.hovered shouldBe Some(WindowControlKind.Close)
    hoveredAt(overClose, 40, 0).runtime.titleBar.hovered shouldBe None
    hoveredAt(overClose, 40, 5).runtime.titleBar.hovered shouldBe None
  }
