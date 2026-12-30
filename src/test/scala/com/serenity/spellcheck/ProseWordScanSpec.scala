package com.serenity.spellcheck

import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The tokenizer finds words and skips markup by scanning the line itself rather than with regular expressions, which
  * cost the whole check of a novel most of its tokenizing time (#3225). It must find exactly what the expressions did.
  */
class ProseWordScanSpec extends AnyFlatSpec with Matchers:

  /** The expressions the tokenizer used, kept as the contract the scan is held to. */
  private object Reference:
    private val WordRun = """[\p{L}\p{M}\p{N}]+(?:['’ʼ\-‐‑][\p{L}\p{M}\p{N}]+)*""".r

    private val NotProse = List(
      """(`+).+?\1""",
      """</?[A-Za-z][^<>]*>""",
      """(?i)(?:\b[a-z][a-z0-9+.\-]*://|\bwww\.)[^\s<>]+""",
      """[\w.+\-]+@[\w\-]+(?:\.[\w\-]+)+""",
      """(?<=\])\([^)\s]*"""
    ).mkString("|").r

    def wordsIn(line: String): List[ProseWord] =
      val skipped = NotProse.findAllMatchIn(line).map(found => found.start until found.end).toList
      WordRun
        .findAllMatchIn(line)
        .filterNot(found => skipped.exists(_.contains(found.start)))
        .filterNot(found => found.matched.exists(_.isDigit))
        .map(found => ProseWord(found.matched, found.start, found.end))
        .toList

    def isSentenceInitial(line: String, matchStart: Int): Boolean =
      val precedingNonBlank = line.substring(0, matchStart).reverse.dropWhile(_.isWhitespace)
      precedingNonBlank.isEmpty || precedingNonBlank.headOption.exists(Set('.', '!', '?').contains)

  // Letters, marks and numbers of several kinds and planes, an unpaired surrogate, every joiner, and the characters
  // markup starts with.
  private val pieces: Vector[String] = Vector(
    "a",
    "Z",
    "é",
    "ß",
    "ǅ",
    "ʰ",
    "中",
    "가",
    "\u0301",
    "\u20DD",
    "\u0903",
    "7",
    "Ⅻ",
    "½",
    "٣",
    "𝒜",
    "𐐷",
    0xd800.toChar.toString,
    "'",
    "’",
    "ʼ",
    "-",
    "‐",
    "‑",
    "`",
    "``",
    "<",
    ">",
    "</",
    "<a href=x>",
    "@",
    "a@b.co",
    ":",
    "//",
    "://",
    "http://x",
    "www.",
    "WwW.",
    ".",
    "+",
    "(",
    ")",
    "[",
    "]",
    "](",
    "](x)",
    " ",
    "  ",
    "\t",
    "\u00A0",
    "!",
    "?",
    "_",
    "x1",
    "don’t",
    "well-known",
    "e-mail",
    "https://example.com/a?b=c",
    "`code`",
    "*",
    "#"
  )

  private def lines(seed: Long, count: Int): Iterator[String] =
    val random = new Random(seed)
    Iterator.fill(count)(Iterator.fill(random.nextInt(24))(pieces(random.nextInt(pieces.size))).mkString)

  "The word scan" should "find the words the expressions found, on every line" in
    lines(3225L, 20000).foreach { line =>
      withClue(s"'$line': ")(ProseTokenizer.wordsIn(line) shouldBe Reference.wordsIn(line))
    }

  it should "find the words of a manuscript's prose" in
    List(
      "“Well,” she said — don’t go — it’s 19th-century, isn’t it? He’d ‘seen’ ‘em… ‘Mr. Smith’!",
      "*Chapter 3* opened on a **grey** morning; the 2nd bell rang at 7:15.",
      "> A quote, with [a link](https://example.com) and `inline code`, then e-mail me@example.org."
    ).foreach(line => withClue(line)(ProseTokenizer.wordsIn(line) shouldBe Reference.wordsIn(line)))

  "A line with nothing markup starts with" should "not be scanned for markup" in {
    ProseTokenizer.mayHoldMarkup("The cat sat on the mat, didn’t it? Yes — well-known.") shouldBe false
  }

  "A line with any character markup starts with" should "be scanned for markup" in
    List("a `b`", "<i>", "x@y.z", "see http://a", "www.a", "WWW.A", "[a](b)").foreach { line =>
      withClue(line)(ProseTokenizer.mayHoldMarkup(line) shouldBe true)
    }

  "Whether a word opens its sentence" should "be what reading the line backwards found" in
    lines(1808L, 5000).foreach { line =>
      (0 to line.length).foreach { start =>
        withClue(s"'$line' at $start: ")(
          SpellChecker.isSentenceInitial(line, start) shouldBe Reference.isSentenceInitial(line, start)
        )
      }
    }
