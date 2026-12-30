package com.serenity

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.OverlayViewModel
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class OverlayViewModelMenuBarSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val titles = List("File", "Edit", "View")

  private def withBar(bar: MenuBarState): AppState =
    ChromeOn.initial.copy(runtime = ChromeOn.initial.runtime.copy(menuBar = bar))

  private def overlaysOf(state: AppState) =
    OverlayViewModel.fromState(state, LayoutEngine.calculateLayout(state, ViewportSize(100, 24)))

  "The overlays of a frame" should "paint the in-app menu bar's titles across the top row while it is shown" in {
    val bar  = MenuBarState(MenuBarState.Presence.Always, titles = titles).opened(1)
    val view = overlaysOf(withBar(bar)).menuBar.getOrElse(fail("expected the menu bar"))
    view.rect shouldBe LayoutRect(0, 0, 100, 1)
    view.surfaceId shouldBe Some(UiSurface.MenuBarSurfaceId)
    view.composition.toList.flatMap(_.paintBoxes).map(box => (box.text, box.selected)) shouldBe List(
      (Some(" File "), false),
      (Some(" Edit "), true),
      (Some(" View "), false)
    )
  }

  they should "count the menu bar among every overlay of the frame" in {
    val overlays = overlaysOf(withBar(MenuBarState(MenuBarState.Presence.Always, titles = titles)))
    overlays.all.flatMap(_.surfaceId) should contain(UiSurface.MenuBarSurfaceId)
  }

  they should "have no menu bar while it is hidden" in {
    overlaysOf(withBar(MenuBarState(MenuBarState.Presence.OnAlt, titles = titles))).menuBar shouldBe None
    overlaysOf(ChromeOn.initial).menuBar shouldBe None
  }
