package com.serenity.ui.fonts

import com.serenity.ui.fonts.FontLoader.{FontConfig, TextScaleMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The renderer already draws logical pixels through the display's scale, so text that scaled itself by it too drew
  * twice the size on a HiDPI display (#2389).
  */
class AutoTextScaleSpec extends AnyFlatSpec with Matchers:

  private val fonts =
    FontConfig(fontSize = 13f, textFontSize = 14f, uiFontSize = 12f, textScaleMode = TextScaleMode.Auto)

  "Auto text scale" should "leave sizes at their unscaled values, which the renderer scales to the display" in {
    val resolved = fonts.resolvedTextScale
    (resolved.scaledCodeFontSize, resolved.scaledTextFontSize, resolved.scaledUiFontSize) shouldBe (13f, 14f, 12f)
    resolved.uiChromeScale shouldBe 1.0
  }

  it should "drop a display scale an earlier build saved into the multiplier" in {
    fonts.copy(textScaleMultiplier = 2.0).resolvedTextScale.scaledTextFontSize shouldBe 14f
  }

  "Manual text scale" should "still multiply sizes by its own factor" in {
    val manual = fonts.copy(textScaleMode = TextScaleMode.Manual, textScaleMultiplier = 1.5)
    manual.resolvedTextScale.scaledTextFontSize shouldBe 21f
  }
