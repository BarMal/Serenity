package com.serenity.ui.fonts

import com.serenity.ui.fonts.FontLoader.{FontConfig, TextScaleMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The renderer already draws logical pixels through the display's scale, so text that scaled itself by it too drew
  * twice the size on a HiDPI display (#2389).
  */
class AutoTextScaleSpec extends AnyFlatSpec with Matchers:

  private val fonts = FontConfig(fontSize = 13f, textFontSize = 14f, uiFontSize = 12f, textScaleMode = TextScaleMode.Auto)

  "Auto text scale" should "leave sizes at their scale-1 values on a scaled display, which the renderer scales" in {
    List(1.0, 1.5, 2.0, 3.0).foreach { deviceScale =>
      val resolved = fonts.resolveAutoTextScale(deviceScale)
      withClue(s"device scale $deviceScale: ") {
        (resolved.scaledCodeFontSize, resolved.scaledTextFontSize, resolved.scaledUiFontSize) shouldBe (13f, 14f, 12f)
        resolved.uiChromeScale shouldBe fonts.resolveAutoTextScale(1.0).uiChromeScale
      }
    }
  }

  "Manual text scale" should "still multiply sizes by its own factor, whatever the display's scale" in {
    val manual = fonts.copy(textScaleMode = TextScaleMode.Manual, textScaleMultiplier = 1.5)
    manual.resolveAutoTextScale(2.0).scaledTextFontSize shouldBe 21f
  }
