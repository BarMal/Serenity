package com.serenity.ui.sdl

import com.serenity.ChromeOn
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, MenuBarState, TitleBarState}
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.sdl.SdlLayouts.HitTest
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where a window drawing its own title bar moves and resizes from, as the frame it paints shows it. */
class TitleBarChromeRegionsSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  // A 400 x 300 window of 10 x 20 cells: the title bar is the top 20 pixels, its three controls the last 120 across.
  private val cells = CellMetrics(charWidth = 10, lineHeight = 20, ascent = 15)

  private def withRow(menuBar: MenuBarState, titleBar: TitleBarState): AppState =
    ChromeOn.initial.copy(runtime = ChromeOn.initial.runtime.copy(menuBar = menuBar, titleBar = titleBar))

  private def regions(
    state: AppState,
    units: WindowUnits = WindowUnits.Logical,
    fullScreen: Boolean = false,
    moves: ChromeRegions.MoveBy = ChromeRegions.MoveBy.Sdl
  ): ChromeRegions =
    TitleBarChromeRegions.of(state, cells, cells.viewportSize(400, 300), 400, 300, units, fullScreen, moves)

  private val drawn = withRow(MenuBarState.Off, TitleBarState(drawn = true))

  "A drawn title bar" should "move the window from its row and resize it from 6 pixels at each edge" in {
    val at = regions(drawn)
    at.hitTest(200, 10) shouldBe HitTest.Draggable
    at.hitTest(200, 25) shouldBe HitTest.Normal
    at.hitTest(200, 2) shouldBe HitTest.ResizeTop
    at.hitTest(5, 150) shouldBe HitTest.ResizeLeft
    at.hitTest(6, 150) shouldBe HitTest.Normal
    at.hitTest(399, 299) shouldBe HitTest.ResizeBottomRight
  }

  it should "leave its controls and its menu titles to the application" in {
    val at = regions(withRow(MenuBarState(MenuBarState.Presence.Always, titles = List("File")), TitleBarState(true)))
    List(290, 330, 370).foreach(x => withClue(s"control at $x")(at.hitTest(x, 10) shouldBe HitTest.Normal))
    at.hitTest(30, 10) shouldBe HitTest.Normal
    at.hitTest(270, 10) shouldBe HitTest.Draggable
  }

  it should "stop resizing once the window is maximized, its row still moving it" in {
    val maximized = regions(withRow(MenuBarState.Off, TitleBarState(drawn = true, maximized = true)))
    maximized.hitTest(0, 0) shouldBe HitTest.Draggable
    maximized.hitTest(0, 150) shouldBe HitTest.Normal
    maximized.hitTest(399, 299) shouldBe HitTest.Normal
  }

  it should "leave the press on its row to the window when the window moves itself" in {
    val itself = regions(drawn, moves = ChromeRegions.MoveBy.Application)
    itself.hitTest(200, 10) shouldBe HitTest.Normal
    itself.movesAt(200, 10) shouldBe true
    itself.hitTest(200, 2) shouldBe HitTest.ResizeTop
  }

  it should "stop resizing in full screen" in {
    val full = regions(drawn, fullScreen = true)
    full.hitTest(200, 0) shouldBe HitTest.Draggable
    full.hitTest(0, 150) shouldBe HitTest.Normal
  }

  it should "be given in the window's units" in {
    val at = regions(drawn, units = WindowUnits(2.0))
    at.width shouldBe 800
    at.hitTest(400, 30) shouldBe HitTest.Draggable
    at.hitTest(400, 45) shouldBe HitTest.Normal
    at.hitTest(11, 300) shouldBe HitTest.ResizeLeft
    at.hitTest(12, 300) shouldBe HitTest.Normal
    at.hitTest(700, 20) shouldBe HitTest.Normal
  }

  "A window whose title bar is the window manager's" should "answer nothing of its own" in {
    regions(withRow(MenuBarState.Off, TitleBarState())).hitTest(200, 10) shouldBe HitTest.Normal
    regions(withRow(MenuBarState.Off, TitleBarState())).resizeEdge shouldBe 0
  }
