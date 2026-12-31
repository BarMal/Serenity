package com.serenity

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.OverlayViewModel
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A drawn title bar is painted in the menu bar's row, with the window's title and controls. */
class OverlayViewModelTitleBarSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private def withRow(menuBar: MenuBarState, titleBar: TitleBarState): AppState =
    ChromeOn.initial.copy(runtime = ChromeOn.initial.runtime.copy(menuBar = menuBar, titleBar = titleBar))

  private def rowOf(state: AppState): ResolvedSurfaceComposition =
    OverlayViewModel
      .fromState(state, LayoutEngine.calculateLayout(state, ViewportSize(100, 24)))
      .menuBar
      .flatMap(_.composition)
      .getOrElse(fail("expected the top row"))

  private def controls(row: ResolvedSurfaceComposition): List[WindowControlKind] =
    row.paintBoxes.flatMap(_.focusId.flatMap(TitleBarSurfaceComposition.controlKindOf))

  "The overlays of a frame" should "paint a drawn title bar's title and controls, before Alt shows the menus" in {
    val state = withRow(MenuBarState(MenuBarState.Presence.OnAlt, titles = List("File")), TitleBarState(drawn = true))
    val row   = rowOf(state)
    row.paintBoxes.flatMap(_.text) shouldBe List(WindowTitle.from(state))
    controls(row) shouldBe List(WindowControlKind.Minimize, WindowControlKind.Maximize, WindowControlKind.Close)
  }

  they should "paint the menu titles beside the title once the menu bar shows" in {
    val bar   = MenuBarState(MenuBarState.Presence.OnAlt, titles = List("File")).revealed
    val state = withRow(bar, TitleBarState(drawn = true))
    rowOf(state).paintBoxes.flatMap(_.text) shouldBe List(" File ", WindowTitle.from(state))
  }

  they should "paint Restore for a maximised window" in
    (controls(rowOf(withRow(MenuBarState.Off, TitleBarState(drawn = true, maximized = true)))) should contain(
      WindowControlKind.Restore
    ))
