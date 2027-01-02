package com.serenity

import com.serenity.command.{CommandRegistry, CommandRunner}
import com.serenity.config.AppConfig
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PaletteAnimationSettingsSpec extends AnyFlatSpec with Matchers:

  private given CommandRegistry = CommandRegistry.default

  private def settings(runner: CommandRunner): CommandRunner =
    runner.activate(CommandRegistry.default, AppConfig.conventional).openSettings

  "The palette" should "be animated by default, and not zoomed" in {
    AppConfig.default.surfaceConfig.panelAnimation shouldBe true
    AppConfig.default.surfaceConfig.openingZoom shouldBe false
  }

  "The opening zoom" should "be offered under Experimental, last in Settings" in {
    val groups = settings(CommandRunner.empty).settingsGroups
    groups.last.id shouldBe "settings-experimental"
    groups.last.children.map(_.id) shouldBe List("setting-ui.transitions.opening_zoom")
  }
