package com.serenity.app

import com.serenity.app.GraphicsStartup.Display
import com.serenity.config.AppConfig
import com.serenity.ui.fonts.FontLoader.TextScaleMode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LaunchConfigSpec extends AnyFlatSpec with Matchers:

  private val window = Display.Window(_ => fail("no frame is drawn here"))

  private def scaleOf(config: AppConfig): Double = config.editorConfig.fontConfig.textScaleMultiplier

  "A window's launch config" should "take automatic text to the screen's scale" in {
    scaleOf(LaunchConfig.resolved(AppConfig.default, LaunchOptions(), window, () => 2.0)) shouldBe 2.0
  }

  // Asking for the scale starts AWT, which a terminal launch has no other use for.
  "A terminal's launch config" should "be resolved without asking for the screen's scale" in {
    val resolved =
      LaunchConfig.resolved(AppConfig.default, LaunchOptions(), Display.Terminal, () => fail("asked for the scale"))
    scaleOf(resolved) shouldBe 1.0
  }

  it should "keep a scale the user fixed by hand" in {
    val manual = AppConfig.default.withFontConfig(
      AppConfig.default.editorConfig.fontConfig.copy(textScaleMode = TextScaleMode.Manual, textScaleMultiplier = 1.5)
    )
    scaleOf(LaunchConfig.resolved(manual, LaunchOptions(), Display.Terminal, () => 2.0)) shouldBe 1.5
  }

  it should "still take what the command line asks for" in {
    LaunchConfig.resolved(AppConfig.default, LaunchOptions(eco = true), Display.Terminal, () => 1.0) shouldBe
      LaunchConfig.withTextScale(EcoMode.applyIfRequested(AppConfig.default, LaunchOptions(eco = true)), 1.0)
  }
