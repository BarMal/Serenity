package com.serenity

import com.serenity.config.MenuLetterUnderline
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

  private def underlinedOf(state: AppState): List[Option[Int]] =
    overlaysOf(state).menuBar.toList
      .flatMap(_.composition.toList.flatMap(_.paintBoxes))
      .map(
        _.segments.headOption.flatMap(_.mnemonic)
      )

  "The menu bar's letters" should "not be underlined on a bar at rest, by default" in {
    underlinedOf(withBar(MenuBarState(MenuBarState.Presence.Always, titles = titles))) shouldBe List(None, None, None)
  }

  they should "be underlined while a menu is open, past each title's leading space" in {
    val open = MenuBarState(MenuBarState.Presence.Always, titles = titles).opened(0)
    underlinedOf(withBar(open)) shouldBe List(Some(1), Some(1), Some(1))
  }

  they should "be underlined on a bar at rest when ui.menu_bar.underline_letters is always" in {
    val state = withBar(MenuBarState(MenuBarState.Presence.Always, titles = titles))
    val always = state.copy(persisted =
      state.persisted.copy(config = state.persisted.config.withMenuLetterUnderline(MenuLetterUnderline.Always))
    )
    underlinedOf(always) shouldBe List(Some(1), Some(1), Some(1))
  }
