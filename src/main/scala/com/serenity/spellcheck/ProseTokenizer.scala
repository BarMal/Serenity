package com.serenity.spellcheck

import scala.annotation.tailrec
import scala.util.matching.Regex

import com.serenity.state.models.ProseRegion

/** A candidate word on one line of text, `start` inclusive and `end` exclusive. */
final private[spellcheck] case class ProseWord(text: String, start: Int, end: Int)

/** One line of text and the candidate words in it. */
final private[spellcheck] case class ProseLine(index: Int, text: String, words: List[ProseWord])

/** Finds the words of a document that spelling applies to (#1808). Markdown syntax that merely sits next to prose --
  * code, link targets, tags, front matter -- is not prose, and checking it flags `https`, `github` and variable names.
  */
private[spellcheck] object ProseTokenizer:

  private val NotProse: Regex = List(
    """(`+).+?\1""",
    """</?[A-Za-z][^<>]*>""",
    """(?i)(?:\b[a-z][a-z0-9+.\-]*://|\bwww\.)[^\s<>]+""",
    """[\w.+\-]+@[\w\-]+(?:\.[\w\-]+)+""",
    """(?<=\])\([^)\s]*"""
  ).mkString("|").r

  private val Hyphens = Set('-', '‐', '‑')

  def lines(text: String): List[ProseLine] =
    val start: (ProseRegion, List[ProseLine]) = (ProseRegion.Prose, Nil)
    val (_, tokenized) = text.split("\n", -1).zipWithIndex.foldLeft(start) {
      case ((region, acc), (line, index)) =>
        val (next, words) = step(region, line, index)
        (next, ProseLine(index, line, words) :: acc)
    }
    tokenized.reverse.filter(_.words.nonEmpty)

  /** The hyphen-separated parts of `word`, or `word` itself when it has no hyphen. */
  def hyphenParts(word: ProseWord): List[ProseWord] =
    val breaks = word.text.indices.filter(index => Hyphens.contains(word.text.charAt(index)))
    val bounds = (-1 +: breaks) zip (breaks :+ word.text.length)
    bounds.toList.map((hyphen, next) =>
      ProseWord(word.text.substring(hyphen + 1, next), word.start + hyphen + 1, word.start + next)
    )

  /** The region the line after `line` opens in, and the candidate words in `line` itself. */
  def step(region: ProseRegion, line: String, index: Int): (ProseRegion, List[ProseWord]) =
    val next = regionAfter(region, line, index)
    (next, if region == ProseRegion.Prose && next == ProseRegion.Prose then wordsIn(line) else Nil)

  /** The region the line after `line` opens in, found without reading `line`'s words. */
  def regionAfter(region: ProseRegion, line: String, index: Int): ProseRegion =
    val trimmed = line.trim
    region match
      case ProseRegion.FrontMatter =>
        if trimmed == "---" || trimmed == "..." then ProseRegion.Prose else ProseRegion.FrontMatter
      case ProseRegion.Fence(marker) =>
        if trimmed.startsWith(marker.toString * 3) then ProseRegion.Prose else region
      case ProseRegion.Prose if index == 0 && trimmed == "---" => ProseRegion.FrontMatter
      case ProseRegion.Prose => fenceMarker(trimmed).fold(ProseRegion.Prose)(ProseRegion.Fence(_))

  private def fenceMarker(trimmed: String): Option[Char] =
    List('`', '~').find(marker => trimmed.startsWith(marker.toString * 3))

  /** Whether `line` holds a character one of the markup forms skipped as not prose starts with. A line without one
    * cannot hold any, and most lines of prose have none, so the search for them is skipped.
    */
  def mayHoldMarkup(line: String): Boolean =
    line.indexOf('`') >= 0 || line.indexOf('<') >= 0 || line.indexOf('@') >= 0 || line.contains("://") ||
      line.contains("](") || holdsWww(line)

  /** Whether `line` has "www." in any case, which a link may start with. Read from each dot, since most lines have few.
    */
  private def holdsWww(line: String): Boolean =
    @tailrec
    def from(dot: Int): Boolean =
      dot >= 0 && (dot >= 3 && line.regionMatches(true, dot - 3, "www.", 0, 4) || from(line.indexOf('.', dot + 1)))
    from(line.indexOf('.'))

  private[spellcheck] def wordsIn(line: String): List[ProseWord] =
    val skipped =
      if mayHoldMarkup(line) then NotProse.findAllMatchIn(line).map(found => found.start until found.end).toList
      else Nil
    wordRuns(line, 0, Nil).reverse
      .filterNot(word => skipped.exists(_.contains(word.start)))
      .filterNot(_.text.exists(_.isDigit))

  /** The words of `line` from `from` on, newest first: each a run of letters, marks and numbers, and the runs joined to
    * it by single apostrophes (straight, curly, modifier) or hyphens (ASCII, U+2010, U+2011). A word starts at its
    * run's first letter, which keeps "19th-century" from yielding a "th-century" fragment.
    */
  @tailrec
  private def wordRuns(line: String, from: Int, found: List[ProseWord]): List[ProseWord] =
    if from >= line.length then found
    else
      val codePoint = line.codePointAt(from)
      if !isWordCodePoint(codePoint) then wordRuns(line, from + Character.charCount(codePoint), found)
      else
        val end = wordEnd(line, from)
        wordRuns(line, end, ProseWord(line.substring(from, end), from, end) :: found)

  @tailrec
  private def wordEnd(line: String, start: Int): Int =
    val end = runEnd(line, start)
    if end + 1 < line.length && Joiners.contains(line.charAt(end)) && isWordCodePoint(line.codePointAt(end + 1)) then
      wordEnd(line, end + 1)
    else end

  @tailrec
  private def runEnd(line: String, index: Int): Int =
    if index >= line.length then index
    else
      val codePoint = line.codePointAt(index)
      if isWordCodePoint(codePoint) then runEnd(line, index + Character.charCount(codePoint)) else index

  private val Joiners = Set('\'', '’', 'ʼ', '-', '‐', '‑')

  /** The general categories of letters, marks and numbers: what `\p{L}`, `\p{M}` and `\p{N}` match. */
  private val WordCategories: Int = List(
    Character.UPPERCASE_LETTER,
    Character.LOWERCASE_LETTER,
    Character.TITLECASE_LETTER,
    Character.MODIFIER_LETTER,
    Character.OTHER_LETTER,
    Character.NON_SPACING_MARK,
    Character.ENCLOSING_MARK,
    Character.COMBINING_SPACING_MARK,
    Character.DECIMAL_DIGIT_NUMBER,
    Character.LETTER_NUMBER,
    Character.OTHER_NUMBER
  ).foldLeft(0)((categories, category) => categories | (1 << category))

  private def isWordCodePoint(codePoint: Int): Boolean =
    (WordCategories >> Character.getType(codePoint) & 1) == 1
