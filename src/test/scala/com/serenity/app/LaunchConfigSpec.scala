package com.serenity.app

import com.serenity.config.AppConfig
import com.serenity.ui.fonts.FontLoader.TextScaleMode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LaunchConfigSpec extends AnyFlatSpec with Matchers:

  private def scaleOf(config: AppConfig): Double = config.editorConfig.fontConfig.textScaleMultiplier

  // The renderer draws every logical pixel through the display's scale, so automatic text adds none (#2389).
  "A launch config" should "leave automatic text unscaled" in {
    val savedByAnEarlierBuild = AppConfig.default.withFontConfig(
      AppConfig.default.editorConfig.fontConfig.copy(textScaleMode = TextScaleMode.Auto, textScaleMultiplier = 2.0)
    )
    scaleOf(LaunchConfig.resolved(savedByAnEarlierBuild, LaunchOptions())) shouldBe 1.0
  }

  it should "keep a scale the user fixed by hand" in {
    val manual = AppConfig.default.withFontConfig(
      AppConfig.default.editorConfig.fontConfig.copy(textScaleMode = TextScaleMode.Manual, textScaleMultiplier = 1.5)
    )
    scaleOf(LaunchConfig.resolved(manual, LaunchOptions())) shouldBe 1.5
  }

  it should "still take what the command line asks for" in {
    LaunchConfig.resolved(AppConfig.default, LaunchOptions(eco = true)) shouldBe
      EcoMode.applyIfRequested(AppConfig.default, LaunchOptions(eco = true))
  }
