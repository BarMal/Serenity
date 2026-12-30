package com.serenity.state.manager

import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MenuBarDamageSpec extends AnyFlatSpec with Matchers:

  private val titles = List("File", "Edit")

  private def withBar(bar: MenuBarState): AppState =
    AppState.empty.copy(runtime = AppState.empty.runtime.copy(menuBar = bar))

  private def damage(before: MenuBarState, after: MenuBarState): Damage =
    DerivedSurfaceDamage.between(withBar(before), withBar(after))

  "The in-app menu bar" should "damage the whole frame when it shows or goes, as the chrome below it moves" in {
    val onAlt = MenuBarState(MenuBarState.Presence.OnAlt, titles = titles)
    damage(onAlt, onAlt.revealed) shouldBe Damage.Everything
    damage(onAlt.revealed, onAlt) shouldBe Damage.Everything
  }

  it should "damage only its own row when the menu open in it changes" in {
    val shown  = MenuBarState(MenuBarState.Presence.Always, titles = titles)
    val opened = damage(shown, shown.opened(1))
    opened shouldBe Damage.Surface(UiSurface.MenuBarSurfaceId)
    Damage.isBufferRowsOrChromeOnly(opened) shouldBe true
    Damage.touchesMenuBar(opened) shouldBe true
  }

  it should "damage nothing when it does not change" in {
    val shown = MenuBarState(MenuBarState.Presence.Always, titles = titles)
    damage(shown, shown) shouldBe Damage.Nothing
    damage(MenuBarState.Off, MenuBarState.Off) shouldBe Damage.Nothing
  }

  it should "damage only its own row when Alt held down underlines its letters, and again when let go" in {
    val shown = MenuBarState(MenuBarState.Presence.Always, titles = titles)
    damage(shown, shown.withAltHeld(true)) shouldBe Damage.Surface(UiSurface.MenuBarSurfaceId)
    damage(shown.withAltHeld(true), shown) shouldBe Damage.Surface(UiSurface.MenuBarSurfaceId)
  }

  it should "damage nothing when Alt is held with the bar hidden" in {
    val hidden = MenuBarState(MenuBarState.Presence.OnAlt, titles = titles)
    damage(hidden, hidden.withAltHeld(true)) shouldBe Damage.Nothing
  }
