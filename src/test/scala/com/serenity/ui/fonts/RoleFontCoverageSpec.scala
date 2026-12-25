package com.serenity.ui.fonts

import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.text.fallback.FontSlot
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Resolving a logical family to one physical face must not make a glyph undrawable: whatever the logical font could
  * show, directly or through its composite component fonts, the role's fallback chain still reaches, because its last
  * slot stays the composite `Dialog`.
  */
class RoleFontCoverageSpec extends AnyFlatSpec with Matchers:

  private val samples = Map(
    "CJK"     -> "日本語のテキスト 漢字 한국어",
    "emoji"   -> "😀🎉👍❤️🚀",
    "symbols" -> "→ ← ⇒ ∑ ∞ ≠ ≤ ┌─┐│└┘ ✓ ✗ ★ © ™"
  )

  private def codePoints(text: String): Vector[Int] = text.codePoints().toArray.toVector.filterNot(_ == ' '.toInt)

  private def chainCovers(font: FontSpec, codePoint: Int): Boolean =
    val chain = TestMeasure.measurer.glyphCoverage(font, FontConfigFallback)
    (0 until chain.slotCount).exists(slot => chain.covers(FontSlot(slot), codePoint))

  private val FontConfigFallback = FontLoader.FontConfig().fallback

  List("SansSerif" -> "prose", "SansSerif" -> "UI", "Serif" -> "serif prose").foreach { (logical, role) =>
    samples.foreach { (name, text) =>
      s"The $role font ($logical) chain" should s"still reach every $name glyph the logical font could show" in {
        val before = TestFontSpecs.logical(logical, 12f)
        val after  = FontLoader.logicalSpec(LogicalFontFamilies.system.resolve(logical), 12f)
        val lost   = codePoints(text).filter(cp => chainCovers(before, cp) && !chainCovers(after, cp))
        withClue(s"$name codepoints covered before but not after (${after.family}): ${lost.map(_.toHexString)}; ")(
          lost shouldBe empty
        )
      }
    }
  }
