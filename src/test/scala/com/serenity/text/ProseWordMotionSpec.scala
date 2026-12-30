package com.serenity.text

import scala.annotation.tailrec

import com.serenity.text.TextEditing.{CharacterSource, StringCharacterSource}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** Word motion in prose (#3225): a word is what lies between spaces, so `don't`, `rock'n'roll`, `e.g.` and `3.14` are
  * one word each; dashes separate words; a line end is a stop of its own, and a word delete never crosses one.
  *
  * Each owner decision is one row group, so flipping it is a change to that group alone.
  */
class ProseWordMotionSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  /** `marked` with each `|` taken out and its position recorded: the stops forward motion makes, and with the start of
    * the text, the stops backward motion makes.
    */
  final private case class Marked(text: String, stops: Vector[Int])

  private def marked(withBars: String): Marked =
    @tailrec
    def loop(rest: List[Char], text: StringBuilder, stops: Vector[Int]): Marked =
      rest match
        case Nil          => Marked(text.result(), stops)
        case '|' :: tail  => loop(tail, text, stops :+ text.length)
        case char :: tail => loop(tail, text += char, stops)
    loop(withBars.toList, StringBuilder(), Vector.empty)

  private def forwardStops(source: CharacterSource): Vector[Int] =
    @tailrec
    def loop(offset: Int, acc: Vector[Int]): Vector[Int] =
      if offset >= source.length then acc
      else
        val next = ProseWordMotion.next(source, offset)
        if next <= offset then acc :+ next else loop(next, acc :+ next)
    loop(0, Vector.empty)

  private def backwardStops(source: CharacterSource): Vector[Int] =
    @tailrec
    def loop(offset: Int, acc: Vector[Int]): Vector[Int] =
      if offset <= 0 then acc
      else
        val previous = ProseWordMotion.previous(source, offset)
        if previous >= offset then acc :+ previous else loop(previous, acc :+ previous)
    loop(source.length, Vector.empty)

  private def checkStops(withBars: String): Unit =
    val Marked(text, stops) = marked(withBars)
    val source              = StringCharacterSource(text)
    withClue(s"forward over '$text': ")(forwardStops(source) shouldBe stops.filter(_ > 0))
    withClue(s"backward over '$text': ")(
      backwardStops(source) shouldBe (stops :+ 0).distinct.filter(_ < text.length).sorted.reverse
    )

  /** The text left by a word delete at the `^` in `withCaret`, backwards then forwards. */
  private def afterDeletes(withCaret: String): (String, String) =
    val caret  = withCaret.indexOf('^')
    val text   = withCaret.patch(caret, "", 1)
    val source = StringCharacterSource(text)
    val start  = ProseWordMotion.deleteBackwardFrom(source, caret)
    val end    = ProseWordMotion.deleteForwardTo(source, caret)
    (text.patch(start, "", caret - start), text.patch(caret, "", end - caret))

  private def bareWordAt(text: String, offset: Int): Option[String] =
    ProseWordMotion.bareWordAt(StringCharacterSource(text), offset).map((start, end) => text.substring(start, end))

  // Owner decision: opening punctuation belongs to the word after it, so motion lands before an opening quote or
  // bracket, and deleting the word takes the quote with it.
  private val openingPunctuationRows = List(
    "He |said, |“Hello.” |Then |left.|",
    "He |said, |\"Hello.\" |Then |left.|",
    "|(aside) |text|",
    "|'tis |the |season|"
  )

  // Owner decision: every line end is a boundary. Motion pauses once at the end of a line, then goes on to the first
  // word of the next line with any words on it.
  private val lineEndRows = List(
    "first |para.|\n\n|Second |para|",
    "Roses |are |red,|\n|Violets |are |blue|",
    "end|\n   \n\t\n|start|"
  )

  // Owner decision: a hyphenated compound is one word for motion (whole-word find, on UAX #29, still sees `well` in it).
  private val hyphenRows = List(
    "|well-known |fact|",
    "a |well‐known |fact|",
    "|mother-in-law |visits|"
  )

  private val apostropheRows = List(
    "|don't |stop|",
    "|don’t |stop|",
    "|rock'n'roll |band|",
    "|rock’n’roll |band|",
    "|the |dogs' |bones|",
    "|it’s |fine|"
  )

  private val dashRows = List(
    "|wait—|what |now|",
    "|wait — |what |now|",
    "|pages |10–|20 |here|",
    "|wait--|what|",
    "|see ― |there|"
  )

  private val punctuationRows = List(
    "|wait... |what|",
    "|wait… |what|",
    "|wait…|what|",
    "|Really?! |Yes|",
    "|end |of |sentence. |Next |one|",
    "|e.g. |this|",
    "|3.14 |and |1,000|",
    "|café |naïve|"
  )

  private val unchangedFromCodeRows = List(
    "|我们|今天|去|公园|",
    "go |我们|今天|去|公园 |now|",
    "a |🏳️‍🌈 |b|",
    "|a|👨‍👩‍👧|b|"
  )

  behavior of "Prose word motion"

  it should "keep opening punctuation with the word after it" in openingPunctuationRows.foreach(checkStops)

  it should "pause once at each line end" in lineEndRows.foreach(checkStops)

  it should "move over a hyphenated compound as one word" in hyphenRows.foreach(checkStops)

  it should "keep a word whole across its apostrophes" in apostropheRows.foreach(checkStops)

  it should "let dashes separate words without stopping on them" in dashRows.foreach(checkStops)

  it should "keep trailing punctuation, abbreviations and numbers with their word" in punctuationRows.foreach(
    checkStops
  )

  it should "stop where word motion in code does inside spaceless scripts and around emoji" in
    unchangedFromCodeRows.foreach(checkStops)

  "Whole-word find" should "still see the parts of a hyphenated compound, unlike motion" in {
    val text = "a well-known fact"
    TextEditing.isWholeWordRange(StringCharacterSource(text), 2, 6) shouldBe true
  }

  behavior of "A prose word delete"

  it should "take the word before the caret with its trailing punctuation and the spaces after it" in {
    afterDeletes("He said, “Hello.” ^Then left.") shouldBe ("He said, Then left.", "He said, “Hello.” left.")
    afterDeletes("He said, “Hello.”^ Then left.") shouldBe ("He said,  Then left.", "He said, “Hello.”Then left.")
    afterDeletes("I don't^ know") shouldBe ("I  know", "I don'tknow")
  }

  it should "take an opening quote with the word after it" in {
    afterDeletes("He said, ^“Hello.” Then") shouldBe ("He “Hello.” Then", "He said, Then")
  }

  it should "stop at a dash, deleting the dash with the word before it" in {
    afterDeletes("wait—what^") shouldBe ("wait—", "wait—what")
    afterDeletes("wait—^what") shouldBe ("what", "wait—")
  }

  it should "delete only the line break at the start or end of a paragraph" in {
    afterDeletes("first para.\n\n^Second para") shouldBe ("first para.Second para", "first para.\n\npara")
    afterDeletes("first para.^\n\nSecond para") shouldBe (
      "first ^\n\nSecond para".replace("^", ""),
      "first para.Second para"
    )
    afterDeletes("one\n   \n^two") shouldBe ("onetwo", "one\n   \n")
  }

  it should "delete to the end of the last word on a line, not across the line end" in {
    afterDeletes("^para.\n\nnext") shouldBe ("para.\n\nnext", "\n\nnext")
    afterDeletes("pa^ra.\nnext") shouldBe ("ra.\nnext", "pa\nnext")
  }

  behavior of "The bare word"

  it should "be the word at a click or caret without its leading and trailing punctuation" in {
    bareWordAt("He said, “Hello.” Then", 5) shouldBe Some("said")
    bareWordAt("He said, “Hello.” Then", 12) shouldBe Some("Hello")
    bareWordAt("I don't know", 6) shouldBe Some("don't")
    bareWordAt("I don't know", 2) shouldBe Some("don't")
    bareWordAt("rock'n'roll", 5) shouldBe Some("rock'n'roll")
    bareWordAt("see (aside) here", 6) shouldBe Some("aside")
    bareWordAt("a well-known fact", 8) shouldBe Some("well-known")
    bareWordAt("e.g. this", 1) shouldBe Some("e.g")
    bareWordAt("pi is 3.14.", 7) shouldBe Some("3.14")
  }

  it should "be the word the caret sits just after" in {
    bareWordAt("I don't know", 7) shouldBe Some("don't")
  }

  it should "be the punctuation itself when a word is nothing but punctuation" in {
    bareWordAt("Really ?! Yes", 7) shouldBe Some("?!")
    bareWordAt("wait — what", 5) shouldBe Some("—")
  }

  it should "be nothing in a run of spaces" in {
    bareWordAt("a   b", 2) shouldBe None
  }

  private val proseText: Gen[String] =
    Gen
      .listOf(
        Gen.oneOf(
          Gen.alphaLowerStr.map(_.take(6)),
          Gen.oneOf(
            " ",
            "  ",
            "\n",
            "\n\n",
            ", ",
            ". ",
            "—",
            "–",
            "-",
            "'",
            "’",
            "“",
            "”",
            "…",
            "?!",
            "é",
            "我们",
            "🏳️‍🌈"
          )
        )
      )
      .map(_.mkString)

  behavior of "Prose word motion, for any text"

  it should "never land inside a grapheme cluster" in
    forAll(proseText) { text =>
      val source = StringCharacterSource(text)
      (forwardStops(source) ++ backwardStops(source)).foreach(stop =>
        TextEditing.graphemeBoundaryBeforeOrAt(source, stop) shouldBe stop
      )
    }

  it should "always move, until it reaches the end it is moving towards" in
    forAll(proseText) { text =>
      val source = StringCharacterSource(text)
      (0 until text.length).foreach { offset =>
        ProseWordMotion.next(source, offset) should be > offset
        ProseWordMotion.previous(source, offset + 1) should be < (offset + 1)
      }
    }

  it should "never delete across a line end, unless it deletes nothing but the line break" in
    forAll(proseText) { text =>
      val source = StringCharacterSource(text)
      (0 to text.length).foreach { caret =>
        val back    = text.substring(ProseWordMotion.deleteBackwardFrom(source, caret), caret)
        val forward = text.substring(caret, ProseWordMotion.deleteForwardTo(source, caret))
        List(back, forward).foreach(deleted =>
          (deleted.contains('\n') && deleted.exists(!_.isWhitespace)) shouldBe false
        )
      }
    }
