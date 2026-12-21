package com.serenity.text

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where a join's edges may end (#2763). */
class TextSummaryCutSpec extends AnyFlatSpec with Matchers:

  "The ASCII table of cuts" should "answer every pair of ASCII characters as the full rule does" in {
    val disagreements = for
      before <- 1 until 0x80
      after  <- 1 until 0x80
      if TextSummary.isCut(s"${before.toChar}${after.toChar}", 1) != TextSummary.cutBetween(before, after)
    yield f"U+$before%04X U+$after%04X"
    disagreements shouldBe empty
  }

  "A cut" should "fall after a space or a bang, and never inside a word, after a comma or a hyphen, or between CR and LF" in {
    TextSummary.isCut("a b", 2) shouldBe true
    TextSummary.isCut("a!b", 2) shouldBe true
    TextSummary.isCut("1,000", 2) shouldBe false
    TextSummary.isCut("ab", 1) shouldBe false
    TextSummary.isCut("a-b", 2) shouldBe false
    TextSummary.isCut("a\r\nb", 2) shouldBe false
    TextSummary.isCut("a\r\nb", 3) shouldBe true
  }

  it should "never fall before a combining mark or a joiner, nor inside a flag or a Thai or Han run" in {
    TextSummary.isCut(" \u0301", 1) shouldBe false
    TextSummary.isCut(" \u200d", 1) shouldBe false
    TextSummary.isCut("🇺🇸", 2) shouldBe false
    TextSummary.isCut("สวัสดี", 2) shouldBe false
    TextSummary.isCut("東京", 1) shouldBe false
  }
