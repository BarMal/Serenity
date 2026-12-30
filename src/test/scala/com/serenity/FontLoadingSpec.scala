package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontLoader, LogicalFontFamilies}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FontLoadingSpec extends AnyFlatSpec with Matchers:

  "FontLoader" should "load the configured code font family" in {
    val config = FontConfig(codeFontFamily = FontLoader.BundledCodeFontFamily, fontSize = 12.0f)
    val font   = FontLoader.loadCodeSpec(config).unsafeRunSync()

    font.family should not be empty
    font.sizePt shouldBe 12.0f
  }

  it should "preview the bundled code font with the same family used at runtime" in {
    val config      = FontConfig(codeFontFamily = FontLoader.BundledCodeFontFamily, fontSize = 12.0f)
    val runtimeFont = FontLoader.loadCodeSpec(config).unsafeRunSync()
    val previewFont = FontLoader.previewCodeSpec(config)

    previewFont.faceName shouldBe runtimeFont.faceName
  }

  it should "load the configured text font family" in {
    val config = FontConfig(textFontFamily = LogicalFontFamilies.SansSerif, fontSize = 12.0f)
    val font   = FontLoader.loadTextSpec(config).unsafeRunSync()

    font.family should not be empty
    font.sizePt shouldBe 12.0f
  }

  it should "load the UI font from its own family rather than code or text font families" in {
    val config = FontConfig(
      codeFontFamily = LogicalFontFamilies.Monospaced,
      textFontFamily = LogicalFontFamilies.Serif,
      uiFontFamily = LogicalFontFamilies.SansSerif,
      fontSize = 17.0f,
      uiFontSize = 13.0f
    )

    val font = FontLoader.loadUiSpec(config).unsafeRunSync()

    font.family shouldBe LogicalFontFamilies.system.resolve(LogicalFontFamilies.SansSerif)
    font.sizePt shouldBe 13.0f
  }

  it should "keep the UI font stable when only the code font family changes" in {
    val before = FontLoader.previewUiSpec(
      FontConfig(
        codeFontFamily = LogicalFontFamilies.Monospaced,
        textFontFamily = LogicalFontFamilies.Serif,
        uiFontFamily = LogicalFontFamilies.SansSerif
      )
    )
    val after = FontLoader.previewUiSpec(
      FontConfig(
        codeFontFamily = LogicalFontFamilies.DialogInput,
        textFontFamily = LogicalFontFamilies.Serif,
        uiFontFamily = LogicalFontFamilies.SansSerif
      )
    )

    after.family shouldBe before.family
    after.sizePt shouldBe before.sizePt
  }

  it should "apply text ligatures when enabled" in {
    val font = FontLoader
      .loadTextSpec(FontConfig(textFontFamily = LogicalFontFamilies.SansSerif, textLigatures = true))
      .unsafeRunSync()

    font.ligatures shouldBe true
  }

  it should "apply UI ligatures independently when enabled" in {
    val font = FontLoader
      .loadUiSpec(FontConfig(uiFontFamily = LogicalFontFamilies.SansSerif, uiLigatures = true, textLigatures = false))
      .unsafeRunSync()

    font.ligatures shouldBe true
  }

  private val configs: List[(String, FontConfig)] = List(
    "default"                      -> FontConfig(),
    "bundled code, no ligatures"   -> FontConfig(enableLigatures = false),
    "sizes 18.5 / 15 / 9"          -> FontConfig(fontSize = 18.5f, textFontSize = 15f, uiFontSize = 9f),
    "scaled 2x"                    -> FontConfig(textScaleMultiplier = 2.0),
    "logical code family"          -> FontConfig(codeFontFamily = LogicalFontFamilies.Monospaced),
    "bundled family named as text" -> FontConfig(textFontFamily = "Courier Prime", uiFontFamily = "Monaspace Neon"),
    "missing families" -> FontConfig(
      codeFontFamily = "NoSuchFont",
      textFontFamily = "NoSuchFont",
      uiFontFamily = "NoSuchFont"
    ),
    "ligatures on every role"  -> FontConfig(enableLigatures = true, textLigatures = true, uiLigatures = true),
    "ligatures off every role" -> FontConfig(enableLigatures = false, textLigatures = false, uiLigatures = false)
  )

  it should "hand the runtime, through its effects, the role fonts it previews" in
    configs.foreach { (name, config) =>
      withClue(s"$name: ") {
        FontLoader.loadCodeSpec(config).unsafeRunSync() shouldBe FontLoader.previewCodeSpec(config)
        FontLoader.loadTextSpec(config).unsafeRunSync() shouldBe FontLoader.previewTextSpec(config)
        FontLoader.loadUiSpec(config).unsafeRunSync() shouldBe FontLoader.previewUiSpec(config)
      }
    }

  /** A machine with two families installed, fixed here so the case does not hang on this machine's fonts. Fontconfig
    * names one of them for each generic family, as it would on a Linux desktop.
    */
  private val installed = List("DejaVu Sans Mono", "DejaVu Serif")

  private val fixedMachine = new LogicalFontFamilies(
    "Linux",
    installed.map(_.toLowerCase).toSet,
    generic => Some(if generic == "monospace" then installed.head else installed.last)
  )

  it should "hand the runtime, through its effects, the role fonts it previews in families the machine has installed" in {
    val resolve = fixedMachine.resolve
    List(
      "installed families" -> FontConfig(
        codeFontFamily = installed.head,
        textFontFamily = installed.last,
        uiFontFamily = installed.head
      ),
      "logical families the machine resolves" -> FontConfig(
        codeFontFamily = LogicalFontFamilies.Monospaced,
        textFontFamily = LogicalFontFamilies.Serif,
        uiFontFamily = LogicalFontFamilies.SansSerif
      )
    ).foreach { (name, config) =>
      withClue(s"$name: ") {
        FontLoader.loadCodeSpec(config, resolve).unsafeRunSync() shouldBe FontLoader.previewCodeSpec(config, resolve)
        FontLoader.loadTextSpec(config, resolve).unsafeRunSync() shouldBe FontLoader.previewTextSpec(config, resolve)
        FontLoader.loadUiSpec(config, resolve).unsafeRunSync() shouldBe FontLoader.previewUiSpec(config, resolve)
        FontLoader.previewCodeSpec(config, resolve).family shouldBe installed.head
        FontLoader.previewTextSpec(config, resolve).family shouldBe installed.last
      }
    }
  }

  it should "keep the name of a bundled family a configuration names as a font" in {
    val config = FontConfig(textFontFamily = "Courier Prime", uiFontFamily = "Monaspace Neon")
    FontLoader.previewTextSpec(config).family shouldBe "Courier Prime"
    FontLoader.previewUiSpec(config).family shouldBe "Monaspace Neon"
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
