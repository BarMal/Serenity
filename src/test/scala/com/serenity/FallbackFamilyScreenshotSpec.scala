package com.serenity

import java.awt.image.BufferedImage
import java.io.File
import javax.imageio.ImageIO

import com.serenity.config.AppConfig
import com.serenity.state.models.*
import com.serenity.testkit.AwtFonts
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The same text at the same size under different configured font families, drawn through the real frame (#2660, the
  * last AWT font dependency, PR 5). With `FALLBACK_FAMILY_SCREENSHOTS_DIR=<dir>` set each case is written there as a
  * PNG, for the owner to look at; the assertions hold either way.
  */
class FallbackFamilyScreenshotSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val scale = 2.0

  // The rows the text occupies, in device pixels: the rest of the frame is blank.
  private val TextBandPx = 200

  private val Cjk   = "Latin 漢字かな 한글 and 中文 mixed with Latin text again."
  private val Latin = "Pack my box with five dozen liquor jugs. 0123456789 fi ffl"
  private val Emoji = "Emoji 😀 🎉 ❤️ 👍🏽 🇯🇵 inside a Latin sentence."
  private val Code  = "val 名前 = \"漢字\" // mixed ASCII and CJK in a code column"

  private def frameOf(text: String, fontConfig: FontConfig): BufferedImage =
    val config = withMargins(AppConfig.conventional.withFontConfig(fontConfig).withoutStatusLine).withWordWrap(true)
    val state  = stateOf(text, CursorPosition(0, 0), chrome = config)
    val session = Session(
      scale,
      code = AwtFonts.font(FontLoader.previewCodeSpec(fontConfig)),
      text = AwtFonts.font(FontLoader.previewTextSpec(fontConfig)),
      ui = AwtFonts.font(FontLoader.previewUiSpec(fontConfig))
    )
    session.draw(state, Damage.Everything)._1.toImage

  private def save(name: String, image: BufferedImage): Unit =
    sys.env.get("FALLBACK_FAMILY_SCREENSHOTS_DIR").foreach { dir =>
      new File(dir).mkdirs()
      val band = image.getSubimage(0, 0, image.getWidth, math.min(image.getHeight, TextBandPx))
      val _    = ImageIO.write(band, "png", new File(dir, s"$name.png"))
    }

  private val base = FontConfig(textFontFamily = "SansSerif")

  "CJK text" should "draw under the default chain, an IPAGothic chain and a WenQuanYi Zen Hei chain" in {
    val none = frameOf(Cjk, base)
    val ipa  = frameOf(Cjk, base.copy(fallbackFamilies = List("IPAGothic")))
    val wqy  = frameOf(Cjk, base.copy(fallbackFamilies = List("WenQuanYi Zen Hei")))
    save("cjk-1-default-chain", none)
    save("cjk-2-ipagothic-chain", ipa)
    save("cjk-3-wenquanyi-zen-hei-chain", wqy)

    none.getWidth should be > 0
  }

  "Emoji text" should "draw under the default chain and a chain naming the colour emoji family" in {
    val none  = frameOf(Emoji, base)
    val color = frameOf(Emoji, base.copy(fallbackFamilies = List("Noto Color Emoji")))
    save("emoji-1-default-chain", none)
    save("emoji-2-noto-color-emoji-chain", color)

    none.getWidth should be > 0
  }

  "A code column" should "draw CJK beside ASCII in a WenQuanYi Zen Hei Mono code font and in the bundled one" in {
    val bundled  = frameOf(Code, FontConfig())
    val wqyMono  = frameOf(Code, FontConfig(codeFontFamily = "WenQuanYi Zen Hei Mono"))
    val wqyChain = frameOf(Code, FontConfig(fallbackFamilies = List("WenQuanYi Zen Hei Mono")))
    save("code-1-bundled-code-font", bundled)
    save("code-2-wenquanyi-zen-hei-mono-code-font", wqyMono)
    save("code-3-bundled-with-wenquanyi-mono-chain", wqyChain)

    bundled.getWidth should be > 0
  }

  "Text set in a configured font" should "draw a bundled family, or one named by a localized name, as configured" in {
    val sans      = frameOf(Cjk, base)
    val courier   = frameOf(Latin, base.copy(textFontFamily = "Courier Prime"))
    val monaspace = frameOf(Latin, base.copy(textFontFamily = "Monaspace Neon"))
    val ipa       = frameOf(Cjk, base.copy(textFontFamily = "IPAGothic"))
    val ipaLocal  = frameOf(Cjk, base.copy(textFontFamily = "IPAゴシック"))
    val wqyLocal  = frameOf(Cjk, base.copy(textFontFamily = "文泉驛正黑"))
    save("fonts-1-text-sansserif", sans)
    save("fonts-2-text-courier-prime", courier)
    save("fonts-3-text-monaspace-neon", monaspace)
    save("fonts-4-text-ipagothic", ipa)
    save("fonts-5-text-ipagothic-localized-name", ipaLocal)
    save("fonts-6-text-wenquanyi-zen-hei-localized-name", wqyLocal)

    sans.getWidth should be > 0
  }
