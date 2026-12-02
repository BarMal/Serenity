package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Rows the notice strip takes from the window's top or bottom edge (#2570 item 9): the chrome sits inside what is
  * left, so a strip at the top pushes the tab bar down and one at the bottom pushes the status line up.
  */
class ChromeFrameNoticeRowsSpec extends AnyFlatSpec with Matchers:

  private val viewport = ViewportSize(100, 30)

  "A chrome frame with no notice rows" should "be the frame it always was" in {
    ChromeFrame(inset = 0, tabBarHeight = 1, gutterHeight = 1, viewport = viewport).panelBounds shouldBe
      LayoutRect(0, 1, 100, 28)
  }

  "Rows taken at the top" should "push the tab bar and the panels down" in {
    val frame = ChromeFrame(inset = 0, tabBarHeight = 1, gutterHeight = 1, viewport = viewport, noticeTopRows = 3)

    frame.tabBarRect shouldBe Some(LayoutRect(0, 3, 100, 1))
    frame.panelBounds shouldBe LayoutRect(0, 4, 100, 25)
    frame.gutterRect shouldBe Some(LayoutRect(0, 29, 100, 1))
  }

  "Rows taken at the bottom" should "push the status line and the panels up" in {
    val frame = ChromeFrame(inset = 0, tabBarHeight = 1, gutterHeight = 1, viewport = viewport, noticeBottomRows = 3)

    frame.gutterRect shouldBe Some(LayoutRect(0, 26, 100, 1))
    frame.panelBounds shouldBe LayoutRect(0, 1, 100, 25)
    frame.tabBarRect shouldBe Some(LayoutRect(0, 0, 100, 1))
  }

  they should "move the floating chrome's margin in with them" in {
    val frame = ChromeFrame(inset = 1, tabBarHeight = 1, gutterHeight = 1, viewport = viewport, noticeBottomRows = 3)

    frame.gutterRect.map(_.bottom) shouldBe Some(viewport.height - 3 - 1)
  }
