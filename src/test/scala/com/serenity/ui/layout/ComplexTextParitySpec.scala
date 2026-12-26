package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which text needs more than one glyph per character to be laid out is data: a table of nine ranges, taken from the
  * JDK's `Font.textRequiresLayout` when AWT was removed from layout (#2660). The table itself is what is pinned here.
  */
class ComplexTextParitySpec extends AnyFlatSpec with Matchers:

  "The complex text ranges" should "be the nine the JDK flags, 2,700 characters" in {
    ComplexText.Ranges shouldBe Vector(
      0x0300 -> 0x036f,
      0x0590 -> 0x06ff,
      0x0900 -> 0x0e7f,
      0x0f00 -> 0x109f,
      0x1100 -> 0x11fe,
      0x1780 -> 0x17ff,
      0x200c -> 0x200d,
      0x202a -> 0x202e,
      0x206a -> 0x206f
    )
    ComplexText.Ranges.map((low, high) => high - low + 1).sum shouldBe 2700
  }

  it should "not need layout when the slice is empty" in {
    ComplexText.requiresLayout(Array('̀'), 0, 0) shouldBe false
    ComplexText.requiresLayout(Array.empty[Char], 0, 0) shouldBe false
  }
