package com.serenity.ui.fonts

import com.serenity.testkit.BundledFontSpecs
import com.serenity.text.fallback.FontSlot
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The fonts a fallback chain draws each slot with, derived from the primary so a fallback glyph does not change size,
  * weight or ligature setting mid-line.
  */
class FontFallbackFontsSpec extends AnyFlatSpec with Matchers:

  private val primary = BundledFontSpecs.monaspaceNeon(14.0f).copy(bold = true)

  private val chain = FontFallback(Vector("Material Icons Round"))

  "A chain" should "end in the Dialog logical composite at the primary's style and size" in {
    chain.slotCount shouldBe 3
    val system = chain.specFor(FontSlot(2), primary)
    system.family shouldBe LogicalFontFamilies.Dialog
    system.isBold shouldBe true
    system.sizePt shouldBe 14.0f
  }

  it should "derive each fallback to the primary's style and size" in {
    chain.specFor(FontSlot(1), primary).isBold shouldBe true
    chain.specFor(FontSlot(1), primary).sizePt shouldBe 14.0f
  }

  it should "carry the primary's ligature setting onto the fallbacks" in {
    chain.specFor(FontSlot(1), primary.copy(ligatures = true)).ligatures shouldBe true
    chain.specFor(FontSlot(1), primary.copy(ligatures = false)).ligatures shouldBe false
  }

  it should "draw the primary slot with the primary itself" in {
    chain.specFor(FontSlot.Primary, primary) should be theSameInstanceAs primary
  }
