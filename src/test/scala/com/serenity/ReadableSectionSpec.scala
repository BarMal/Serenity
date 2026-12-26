package com.serenity

import com.serenity.rope.{Balance, Rope}
import com.serenity.ui.accessibility.tree.ReadableSection
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The part of a document a screen reader is given: all of it until its size would make each keystroke slow, then a
  * stretch around the caret that stays put while the caret moves about inside it.
  */
class ReadableSectionSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val limits = ReadableSection.Limits(characters = 80, lines = 16)

  private def around(text: String, caret: Int, previous: Option[ReadableSection] = None): ReadableSection =
    ReadableSection.around(Rope(text), caret, previous, limits)

  private def shown(text: String, section: ReadableSection): String = text.substring(section.from, section.until)

  "A readable section" should "be the whole of a document within the limits" in {
    val text = "one\ntwo\n"
    around(text, 0) shouldBe ReadableSection(0, text.length)
    around("", 0) shouldBe ReadableSection(0, 0)
  }

  it should "hold whole lines around the caret of a document with too many characters" in {
    val text    = (0 until 40).map(n => f"line$n%03d\n").mkString
    val caret   = text.indexOf("line020")
    val section = around(text, caret)

    section.until - section.from should be <= limits.characters
    section.from should be < caret
    section.until should be > caret
    text.charAt(section.from - 1) shouldBe '\n'
    shown(text, section).last shouldBe '\n'
  }

  it should "hold no more than the most lines of a document of very short ones" in {
    val text    = "\n" * 70
    val section = around(text, 35)

    shown(text, section).count(_ == '\n') should be <= limits.lines
    section.from should be < 35
    section.until should be > 35
  }

  it should "cut a line too long to hold, but never inside a character" in {
    val text    = "\uD83D\uDE00" * 200
    val section = around(text, 200)

    section.until - section.from should be <= limits.characters
    section.from  % 2 shouldBe 0
    section.until % 2 shouldBe 0
    section.from should (be > 0 and be < 200)
    section.until should (be > 200 and be < text.length)
  }

  it should "start at the same place while the caret moves about inside it" in {
    val text   = (0 until 40).map(n => f"line$n%03d\n").mkString
    val caret  = text.indexOf("line020")
    val first  = around(text, caret)
    val nearby = around(text, caret + 9, Some(first))

    nearby shouldBe first
  }

  it should "keep its place in a document of very short lines too" in {
    val text  = "\n" * 70
    val first = around(text, 35)

    around(text, 37, Some(first)) shouldBe first
  }

  it should "move once the caret nears its edge" in {
    val text  = (0 until 40).map(n => f"line$n%03d\n").mkString
    val first = around(text, text.indexOf("line020"))
    val moved = around(text, first.until, Some(first))

    moved.from should be > first.from
    moved.until should be > first.until
  }

  it should "reach the document's first and last characters when the caret does" in {
    val text = (0 until 40).map(n => f"line$n%03d\n").mkString

    around(text, 0).from shouldBe 0
    around(text, text.length).until shouldBe text.length
  }

  it should "find the caret again after the text it started in is deleted" in {
    val long    = (0 until 40).map(n => f"line$n%03d\n").mkString
    val last    = around(long, long.length)
    val shorter = long.take(120)
    val section = around(shorter, 10, Some(last))

    section.from shouldBe 0
    section.until should be > 10
  }
