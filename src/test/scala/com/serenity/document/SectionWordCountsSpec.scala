package com.serenity.document

import com.serenity.rope.{Balance, Rope}
import com.serenity.text.{SectionWordMemo, TextCounts}
import com.serenity.ui.layout.{Location, Symbol, SymbolKind}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S3: a section is a heading's body down to the next heading of the same or a higher level, so a chapter's count
  * takes in its scenes. Heading lines themselves are not counted, so the count is the prose whatever the markup.
  */
class SectionWordCountsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def heading(name: String, line: Int, level: Int) =
    Symbol(name, SymbolKind.Heading, Location(line, 0), level = Some(level))

  private val text =
    """# Part One
      |one two three four
      |## Arrival
      |five six
      |### Night
      |seven
      |## Morning
      |eight nine ten""".stripMargin

  private val headings =
    List(heading("Part One", 0, 1), heading("Arrival", 2, 2), heading("Night", 4, 3), heading("Morning", 6, 2))

  "Section word counts" should "count each heading's body together with the sections nested under it" in {
    SectionWordCounts.attach(Rope(text), headings).map(symbol => symbol.name -> symbol.words) shouldBe List(
      "Part One" -> Some(10),
      "Arrival"  -> Some(3),
      "Night"    -> Some(1),
      "Morning"  -> Some(3)
    )
  }

  it should "leave the text before the first heading out of every section" in {
    val withPreamble = "A short preface here\n# Chapter\nbody words"

    SectionWordCounts.attach(Rope(withPreamble), List(heading("Chapter", 1, 1))).map(_.words) shouldBe List(Some(2))
  }

  it should "count a heading on the last line as an empty section" in {
    SectionWordCounts.attach(Rope("words before\n# End"), List(heading("End", 1, 1))).map(_.words) shouldBe List(
      Some(0)
    )
  }

  it should "end a heading without a level at the next heading, as a top-level one" in {
    val symbols = List(
      Symbol("Opening", SymbolKind.Heading, Location(0, 0)),
      Symbol("Second", SymbolKind.Heading, Location(2, 0))
    )

    SectionWordCounts.attach(Rope("Opening\none two\nSecond\nthree"), symbols).map(_.words) shouldBe
      List(Some(2), Some(1))
  }

  it should "leave symbols that are not headings without a count" in {
    val symbols = headings :+ Symbol("3:1", SymbolKind.Bookmark, Location(3, 0))

    SectionWordCounts.attach(Rope(text), symbols).last.words shouldBe None
  }

  it should "read the count off the rope's summaries without materialising the text" in {
    val many    = (0 until 400).map(i => s"## Scene $i\n" + ("word " * 50)).mkString("\n")
    val symbols = (0 until 400).toList.map(i => heading(s"Scene $i", i * 2, 2))

    SectionWordCounts.attach(Rope(many), symbols).flatMap(_.words).distinct shouldBe List(50)
  }

  "A section word memo" should "give the counts a fresh count gives" in {
    SectionWordCounts.attach(Rope(text), headings, SectionWordMemo()) shouldBe SectionWordCounts.attach(
      Rope(text),
      headings
    )
  }

  it should "count again only the section an edit changed" in {
    val memo   = SectionWordMemo()
    val edited = text.replace("five six", "five six seven")
    val _      = SectionWordCounts.attach(Rope(text), headings, memo)

    val (after, segmented) = TextCounts.countSegmentations(SectionWordCounts.attach(Rope(edited), headings, memo))

    segmented shouldBe 1
    after.map(_.words) shouldBe List(Some(11), Some(4), Some(1), Some(3))
  }

  "Formatting a count" should "group thousands and name the unit" in {
    SectionWordCounts.formatted(1) shouldBe "1"
    SectionWordCounts.formatted(1204) shouldBe "1,204"
    SectionWordCounts.formatted(120000) shouldBe "120,000"
    SectionWordCounts.described(1) shouldBe "1 word"
    SectionWordCounts.described(1204) shouldBe "1,204 words"
  }

  "The whole text's count" should "equal a count of all of it, taken from the pieces the sections are counted from" in {
    val text =
      "An epigraph, before any heading.\n# Part One\nIt was late.\n## The Dock\nRain, and the boats' lights.\n# Part Two\n"
    val content  = Rope(text)
    val headings = List(heading("Part One", 1, 1), heading("The Dock", 3, 2), heading("Part Two", 5, 1))

    SectionWordCounts.attachWithTotal(content, headings) shouldBe
      (SectionWordCounts.attach(content, headings), TextCounts.of(text).words)
  }

  it should "count a text with no headings whole" in {
    val text = "Just a few words."

    SectionWordCounts.attachWithTotal(Rope(text), Nil) shouldBe (Nil, TextCounts.of(text).words)
  }
