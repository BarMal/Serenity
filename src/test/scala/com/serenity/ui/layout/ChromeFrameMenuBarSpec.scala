package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The in-app menu bar's row: the window's topmost, across its whole width, with the rest of the chrome below it. */
class ChromeFrameMenuBarSpec extends AnyFlatSpec with Matchers:

  private val viewport = ViewportSize(100, 30)

  "A chrome frame with no menu bar" should "have no menu bar row and be the frame it always was" in {
    val frame = ChromeFrame(inset = 0, tabBarHeight = 1, gutterHeight = 1, viewport = viewport)
    frame.menuBarRect shouldBe None
    frame.panelBounds shouldBe LayoutRect(0, 1, 100, 28)
  }

  "A menu bar row" should "take the window's top row and push the tab bar and the panels down" in {
    val frame = ChromeFrame(inset = 0, tabBarHeight = 1, gutterHeight = 1, viewport = viewport, menuBarHeight = 1)

    frame.menuBarRect shouldBe Some(LayoutRect(0, 0, 100, 1))
    frame.tabBarRect shouldBe Some(LayoutRect(0, 1, 100, 1))
    frame.panelBounds shouldBe LayoutRect(0, 2, 100, 27)
    frame.panelViewport shouldBe ViewportSize(100, 29)
    frame.topMargin shouldBe 1
  }

  it should "stay above a notice that pushes the chrome down" in {
    val frame =
      ChromeFrame(
        inset = 0,
        tabBarHeight = 1,
        gutterHeight = 1,
        viewport = viewport,
        noticeTopRows = 3,
        menuBarHeight = 1
      )

    frame.menuBarRect shouldBe Some(LayoutRect(0, 0, 100, 1))
    frame.noticeTop shouldBe 1
    frame.tabBarRect shouldBe Some(LayoutRect(0, 4, 100, 1))
    frame.panelBounds shouldBe LayoutRect(0, 5, 100, 24)
  }

  it should "span the window outside the floating chrome's margin, which starts below it" in {
    val frame = ChromeFrame(inset = 1, tabBarHeight = 1, gutterHeight = 1, viewport = viewport, menuBarHeight = 1)

    frame.menuBarRect shouldBe Some(LayoutRect(0, 0, 100, 1))
    frame.tabBarRect shouldBe Some(LayoutRect(1, 2, 98, 1))
  }

  it should "push the panels down by its row when there is no tab bar" in {
    val frame = ChromeFrame(inset = 0, tabBarHeight = 0, gutterHeight = 1, viewport = viewport, menuBarHeight = 1)
    frame.panelBounds shouldBe LayoutRect(0, 1, 100, 28)
  }

  "The frame of an app state" should "give the menu bar a row only while the bar is shown" in {
    import com.serenity.state.models.{AppState, MenuBarState}
    def withBar(bar: MenuBarState) = AppState.empty.copy(runtime = AppState.empty.runtime.copy(menuBar = bar))
    val shown                      = withBar(MenuBarState(MenuBarState.Presence.Always))
    ChromeFrame.of(shown, viewport).menuBarRect shouldBe Some(LayoutRect(0, 0, 100, 1))
    ChromeFrame.of(AppState.empty, viewport).menuBarRect shouldBe None
    val hidden = withBar(MenuBarState(MenuBarState.Presence.OnAlt))
    ChromeFrame.of(hidden, viewport).menuBarRect shouldBe None
  }
