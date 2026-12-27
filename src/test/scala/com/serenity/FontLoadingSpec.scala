package com.serenity

import java.awt.Font

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.testkit.AwtFonts
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontLoader, LogicalFontFamilies}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

class FontLoadingSpec extends AnyFlatSpec with Matchers:

  given logger: Logger[IO] = Slf4jLogger.getLogger[IO]

  "FontLoader" should "load the configured code font family" in {
    val config = FontConfig(codeFontFamily = FontLoader.BundledCodeFontFamily, fontSize = 12.0f)
    val font   = AwtFonts.loadCodeFont(config).unsafeRunSync()

    font.getName should not be empty
    font.getSize2D shouldBe 12.0f
  }

  it should "preview the bundled code font with the same family used at runtime" in {
    val config      = FontConfig(codeFontFamily = FontLoader.BundledCodeFontFamily, fontSize = 12.0f)
    val runtimeFont = AwtFonts.loadCodeFont(config).unsafeRunSync()
    val previewFont = AwtFonts.previewCodeFont(config)

    previewFont.getFontName shouldBe runtimeFont.getFontName
  }

  it should "load the configured text font family" in {
    val config = FontConfig(textFontFamily = Font.SANS_SERIF, fontSize = 12.0f)
    val font   = AwtFonts.loadTextFont(config).unsafeRunSync()

    font.getName should not be empty
    font.getSize2D shouldBe 12.0f
  }

  it should "load the UI font from its own family rather than code or text font families" in {
    val config = FontConfig(
      codeFontFamily = Font.MONOSPACED,
      textFontFamily = Font.SERIF,
      uiFontFamily = Font.SANS_SERIF,
      fontSize = 17.0f,
      uiFontSize = 13.0f
    )

    val font = AwtFonts.loadUiFont(config).unsafeRunSync()

    font.getFamily shouldBe LogicalFontFamilies.system.resolve(Font.SANS_SERIF)
    font.getSize2D shouldBe 13.0f
  }

  it should "keep the UI font stable when only the code font family changes" in {
    val before = AwtFonts.previewUiFont(
      FontConfig(codeFontFamily = Font.MONOSPACED, textFontFamily = Font.SERIF, uiFontFamily = Font.SANS_SERIF)
    )
    val after = AwtFonts.previewUiFont(
      FontConfig(codeFontFamily = Font.DIALOG_INPUT, textFontFamily = Font.SERIF, uiFontFamily = Font.SANS_SERIF)
    )

    after.getFamily shouldBe before.getFamily
    after.getSize2D shouldBe before.getSize2D
  }

  it should "apply text ligature attributes when enabled" in {
    val font = AwtFonts
      .loadTextFont(FontConfig(textFontFamily = Font.SANS_SERIF, textLigatures = true))
      .unsafeRunSync()

    Option(font.getAttributes.get(java.awt.font.TextAttribute.LIGATURES)) shouldBe
      Some(java.awt.font.TextAttribute.LIGATURES_ON)
  }

  it should "apply UI ligature attributes independently when enabled" in {
    val font = AwtFonts
      .loadUiFont(FontConfig(uiFontFamily = Font.SANS_SERIF, uiLigatures = true, textLigatures = false))
      .unsafeRunSync()

    Option(font.getAttributes.get(java.awt.font.TextAttribute.LIGATURES)) shouldBe
      Some(java.awt.font.TextAttribute.LIGATURES_ON)
  }

  // issue #1542: UI chrome (panel corner radius, border thickness) is drawn at a scale derived from the UI font
  // size rather than always at its configured pixel value, so it stays proportionate as the font grows.
  it should "keep uiChromeScale neutral at the baseline UI font size" in {
    FontConfig(uiFontSize = FontConfig.BaselineUiFontSizePx).uiChromeScale shouldBe 1.0
  }

  it should "scale uiChromeScale up with a larger UI font size" in {
    FontConfig(uiFontSize = FontConfig.BaselineUiFontSizePx * 2).uiChromeScale shouldBe 2.0
  }

  it should "scale uiChromeScale down with a smaller UI font size" in {
    FontConfig(uiFontSize = FontConfig.BaselineUiFontSizePx / 2).uiChromeScale shouldBe 0.5
  }

  it should "fold the device text-scale multiplier into uiChromeScale, same as scaledUiFontSize" in {
    val config = FontConfig(
      uiFontSize = FontConfig.BaselineUiFontSizePx,
      textScaleMode = FontLoader.TextScaleMode.Manual,
      textScaleMultiplier = 1.5
    )

    config.uiChromeScale shouldBe 1.5
  }
