package com.serenity.state.manager

import com.serenity.config.AppConfigOps.withFileNamePlaces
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

  private def withRow(bar: MenuBarState, titleBar: TitleBarState): AppState =
    AppState.empty.copy(runtime = AppState.empty.runtime.copy(menuBar = bar, titleBar = titleBar))

  "A drawn title bar" should "damage the whole frame when it arrives, as the chrome below its row moves" in
    (DerivedSurfaceDamage.between(
      withRow(MenuBarState.Off, TitleBarState()),
      withRow(MenuBarState.Off, TitleBarState(drawn = true))
    ) shouldBe Damage.Everything)

  it should "damage only its row when Alt shows the menus in it, as the row stays where it is" in {
    val onAlt = MenuBarState(MenuBarState.Presence.OnAlt, titles = titles)
    val drawn = TitleBarState(drawn = true)
    DerivedSurfaceDamage.between(withRow(onAlt, drawn), withRow(onAlt.revealed, drawn)) shouldBe
      Damage.Surface(UiSurface.MenuBarSurfaceId)
  }

  it should "damage only its row when the window is maximised or restored" in {
    val drawn = TitleBarState(drawn = true)
    DerivedSurfaceDamage.between(
      withRow(MenuBarState.Off, drawn),
      withRow(MenuBarState.Off, drawn.copy(maximized = true))
    ) shouldBe
      Damage.Surface(UiSurface.MenuBarSurfaceId)
  }

  it should "damage only its row when the window's title changes" in {
    given com.serenity.rope.Balance = com.serenity.rope.Balance.default
    val config                      = com.serenity.config.AppConfig.default
    val initial                     = AppState.initial(config)
    val drawn = initial.copy(runtime = initial.runtime.copy(titleBar = TitleBarState(drawn = true)))
    val retitled = drawn.copy(persisted =
      drawn.persisted.copy(config = config.withFileNamePlaces(places => places.copy(windowTitle = !places.windowTitle)))
    )
    com.serenity.ui.layout.WindowTitle.from(drawn) should not be com.serenity.ui.layout.WindowTitle.from(retitled)
    DerivedSurfaceDamage.between(drawn, retitled) shouldBe Damage.Surface(UiSurface.MenuBarSurfaceId)
  }
