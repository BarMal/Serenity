package com.serenity.spellcheck

import scala.annotation.tailrec

/** A hunspell affix condition read without a regular expression (#3225, item 5): a sequence of single-character tests
  * that the end of a suffix's base, or the start of a prefix's, must pass, case ignored as the expression ignored it.
  *
  * Only hunspell's plain grammar is read -- literal characters, `.`, `[...]` and `[^...]` -- so each test is one
  * character of the base, as each was of the expression; anything else is left to the expression (see [[parse]]).
  */
final private[spellcheck] class AffixCondition private (tests: Array[AffixCondition.Test], suffix: Boolean):

  /** Whether the condition holds of `base` itself. */
  def holdsFor(base: String): Boolean = holdsWithin(base, 0, base.length, "")

  /** Whether it holds of the base an affix leaves of `word`: for a suffix, `word` from `from` to `until` followed by
    * `strip`; for a prefix, `strip` followed by that part of `word`. The base is read where it lies, not built.
    */
  def holdsWithin(word: String, from: Int, until: Int, strip: String): Boolean =
    until - from + strip.length >= tests.length &&
      (if suffix then endPasses(word, until, strip, 0) else startPasses(word, from, strip, 0))

  /** The k-th test from the end against the k-th character from the base's end: in `strip` first, then in `word`. */
  @tailrec
  private def endPasses(word: String, until: Int, strip: String, k: Int): Boolean =
    k == tests.length || {
      val char =
        if k < strip.length then strip.charAt(strip.length - 1 - k) else word.charAt(until - 1 - (k - strip.length))
      tests(tests.length - 1 - k).passes(char) && endPasses(word, until, strip, k + 1)
    }

  @tailrec
  private def startPasses(word: String, from: Int, strip: String, i: Int): Boolean =
    i == tests.length || {
      val char = if i < strip.length then strip.charAt(i) else word.charAt(from + i - strip.length)
      tests(i).passes(char) && startPasses(word, from, strip, i + 1)
    }

private[spellcheck] object AffixCondition:

  sealed private trait Test:
    def passes(char: Char): Boolean

  private case object AnyChar extends Test:
    def passes(char: Char): Boolean = true

  final private case class OneOf(chars: String, negated: Boolean) extends Test:
    def passes(char: Char): Boolean = contains(char, 0) != negated

    @tailrec
    private def contains(char: Char, at: Int): Boolean =
      at < chars.length && (sameIgnoringCase(chars.charAt(at), char) || contains(char, at + 1))

  /** What `Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE` counts as one character matching another. */
  private def sameIgnoringCase(a: Char, b: Char): Boolean =
    a == b || Character.toUpperCase(a) == Character.toUpperCase(b) ||
      Character.toLowerCase(a) == Character.toLowerCase(b)

  /** Characters a regular expression reads as syntax, outside a class or in one (a range, an intersection, a nested
    * class): a condition with any of them is not hunspell's plain grammar.
    */
  private val Syntax = "\\.[]()|*+?{}^$&-"

  /** `condition` as tests, or `None` when it is not in hunspell's plain grammar -- a range, a group, a quantifier, an
    * escape, an unpaired bracket, a surrogate -- and its expression should read it instead.
    */
  def parse(condition: String, suffix: Boolean): Option[AffixCondition] =
    if condition.exists(Character.isSurrogate) then None
    else tokens(condition, 0, Nil).map(found => AffixCondition(found.reverse.toArray, suffix))

  @tailrec
  private def tokens(condition: String, at: Int, found: List[Test]): Option[List[Test]] =
    if at == condition.length then Some(found)
    else
      condition.charAt(at) match
        case '.' => tokens(condition, at + 1, AnyChar :: found)
        case '[' =>
          val negated = at + 1 < condition.length && condition.charAt(at + 1) == '^'
          val start   = at + (if negated then 2 else 1)
          val close   = condition.indexOf(']', start)
          val chars   = if close < 0 then "" else condition.substring(start, close)
          if close < 0 || chars.isEmpty || chars.exists(Syntax.contains(_)) then None
          else tokens(condition, close + 1, OneOf(chars, negated) :: found)
        case syntax if Syntax.contains(syntax) => None
        case literal => tokens(condition, at + 1, OneOf(literal.toString, negated = false) :: found)
