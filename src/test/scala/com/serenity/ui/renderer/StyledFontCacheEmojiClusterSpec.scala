package com.serenity.ui.renderer

import com.serenity.testkit.TestFonts
import com.serenity.ui.fonts.FontLoader
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #2372: the font a flag, a skin tone or a tag sequence is drawn in has ligatures on, which is what makes the JDK join
  * it into one glyph; the font a CJK character or a symbol falls back to keeps the setting the user chose for the
  * primary. The skin tone is covered here and not by pixels, since the two-cell clip hides what it draws wrongly.
  */
class StyledFontCacheEmojiClusterSpec extends AnyFlatSpec with Matchers:

  private val emoji = FontLoader.emojiFontFamily.getOrElse(fail("the bundled emoji family is not registered"))

  private val plainPrimary = TestFonts.monospaced(14f)
  private val onPrimary    = plainPrimary.copy(ligatures = true)

  "The fallback font asked for with ligatures on" should "have ligatures on when the primary's are off" in {
    StyledFontCache().fallbackSpecFor(plainPrimary, emoji, ligaturesOn = true).ligatures shouldBe true
  }

  it should "have ligatures on when the primary's are on" in {
    StyledFontCache().fallbackSpecFor(onPrimary, emoji, ligaturesOn = true).ligatures shouldBe true
  }

  it should "keep the primary's family, size and style" in {
    val bold = TestFonts.monospaced(20.0f, bold = true)
    val font = StyledFontCache().fallbackSpecFor(bold, emoji, ligaturesOn = true)
    font.family shouldBe emoji
    font.sizePt shouldBe 20.0f
    (font.bold, font.italic) shouldBe (true, false)
  }

  "The fallback font asked for without" should "keep the primary's ligature setting" in {
    val cache = StyledFontCache()
    cache.fallbackSpecFor(plainPrimary, emoji, ligaturesOn = false).ligatures shouldBe false
    cache.fallbackSpecFor(onPrimary, emoji, ligaturesOn = false).ligatures shouldBe true
  }

  "The cache" should "keep one font with ligatures on and another without for the same family" in {
    val cache   = StyledFontCache()
    val cluster = cache.fallbackSpecFor(plainPrimary, emoji, ligaturesOn = true)
    val letter  = cache.fallbackSpecFor(plainPrimary, emoji, ligaturesOn = false)

    cluster should not be letter
    cache.fallbackSpecFor(plainPrimary, emoji, ligaturesOn = true) should be theSameInstanceAs cluster
    cache.fallbackSpecFor(plainPrimary, emoji, ligaturesOn = false) should be theSameInstanceAs letter
  }
