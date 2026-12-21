package com.serenity.text

import scala.annotation.tailrec

import com.ibm.icu.lang.{UCharacter, UProperty, UScript}
import com.ibm.icu.text.BreakIterator

/** Words and characters as a writer counts them (#1949).
  *
  * A word is a UAX#29 word segment of letters or numbers, except that ideographs and kana count one per character, the
  * usual unit for CJK writing goals and the only definition that stays exact when text is split into rope leaves.
  * Letter segments joined by a lone hyphen count once, so "well-known" stays one word as it was under whitespace
  * counting. Punctuation, symbols and emoji are not words. A character is a grapheme cluster, so an emoji ZWJ sequence
  * is one character.
  */
final case class TextCounts(words: Int, characters: Int, nonWhitespaceCharacters: Int):

  def +(that: TextCounts): TextCounts =
    TextCounts(
      words + that.words,
      characters + that.characters,
      nonWhitespaceCharacters + that.nonWhitespaceCharacters
    )

  def -(that: TextCounts): TextCounts =
    TextCounts(
      words - that.words,
      characters - that.characters,
      nonWhitespaceCharacters - that.nonWhitespaceCharacters
    )

object TextCounts:

  private enum SegmentKind:
    case Word, PerCharacter, Hyphen, Other

  private val hyphens: Set[Char] = Set('-', '\u2010', '\u2011')

  /** The placeholders of a rich document's soft breaks (U+FFFC) and blocks (U+2064): not characters of prose. */
  private val InlineAtomPlaceholders: Set[Int] = Set(0xfffc, 0x2064)

  // Separate from `TextEditing`'s iterators: counting sets arbitrary strings, which would evict their cached text.
  private val threadLocalWords: ThreadLocal[BreakIterator] =
    ThreadLocal.withInitial(() => BreakIterator.getWordInstance())

  private val threadLocalCharacters: ThreadLocal[BreakIterator] =
    ThreadLocal.withInitial(() => BreakIterator.getCharacterInstance())

  // One cell per thread, so counting costs a thread-local read and an increment, and no thread sees another's runs.
  private val threadLocalSegmentations: ThreadLocal[Array[Long]] =
    ThreadLocal.withInitial(() => new Array[Long](1))

  /** Runs `body` and returns its result with how many texts the calling thread segmented meanwhile; lets specs prove
    * that building or editing a rope segments nothing. Work other threads do concurrently is not counted, and neither
    * is work `body` hands to another thread.
    */
  private[serenity] def countSegmentations[A](body: => A): (A, Long) =
    val runs   = threadLocalSegmentations.get()
    val before = runs(0)
    val result = body
    (result, runs(0) - before)

  def of(text: String): TextCounts =
    threadLocalSegmentations.get()(0) += 1
    val characters = threadLocalCharacters.get()
    characters.setText(text)
    val words = threadLocalWords.get()
    words.setText(text)
    val (characterCount, nonWhitespaceCount) = countCharacters(characters, text)
    TextCounts(countWords(words, characters, text), characterCount, nonWhitespaceCount)

  private def countCharacters(characters: BreakIterator, text: String): (Int, Int) =
    @tailrec
    def loop(start: Int, count: Int, nonWhitespace: Int): (Int, Int) =
      val end = characters.following(start)
      if end == BreakIterator.DONE then (count, nonWhitespace)
      else
        val codePoint = text.codePointAt(start)
        val visible   = if Character.isWhitespace(codePoint) || InlineAtomPlaceholders.contains(codePoint) then 0 else 1
        loop(end, count + 1, nonWhitespace + visible)

    loop(0, 0, 0)

  private def countWords(words: BreakIterator, characters: BreakIterator, text: String): Int =
    @tailrec
    def loop(start: Int, previous: SegmentKind, beforePrevious: SegmentKind, count: Int): Int =
      val end = words.following(start)
      if end == BreakIterator.DONE then count
      else
        val kind = segmentKind(words.getRuleStatus, text, start, end)
        val added = kind match
          case SegmentKind.Word =>
            if previous == SegmentKind.Hyphen && beforePrevious == SegmentKind.Word then 0 else 1
          case SegmentKind.PerCharacter               => graphemesBetween(characters, start, end)
          case SegmentKind.Hyphen | SegmentKind.Other => 0
        loop(end, kind, previous, count + added)

    loop(0, SegmentKind.Other, SegmentKind.Other, 0)

  private def segmentKind(status: Int, text: String, start: Int, end: Int): SegmentKind =
    if status >= BreakIterator.WORD_KANA && status < BreakIterator.WORD_IDEO_LIMIT then SegmentKind.PerCharacter
    else if status >= BreakIterator.WORD_NONE_LIMIT && status < BreakIterator.WORD_LETTER_LIMIT then SegmentKind.Word
    else if end - start == 1 && hyphens.contains(text.charAt(start)) then SegmentKind.Hyphen
    else SegmentKind.Other

  private def graphemesBetween(characters: BreakIterator, start: Int, end: Int): Int =
    @tailrec
    def loop(offset: Int, count: Int): Int =
      if offset >= end then count
      else loop(characters.following(offset), count + 1)

    loop(start, 0)

/** What a rope node needs to combine its children's counts without rescanning them.
  *
  * Two joined texts count differently from the sum of their counts only around the join, so a join recounts the stored
  * edges either side of it -- `tail` of the left text and `head` of the right -- together and apart, and adds the
  * difference. An edge ends at a [[TextSummary.isCut]]: a place no word or grapheme rule reads across, so whatever is
  * joined beyond an edge cannot change how the text inside it, or behind it, is segmented. That makes the sum exact for
  * rules that reach arbitrarily far (#2763): a word whose apostrophe sits after a long run of combining marks, a run of
  * regional-indicator flags, a dictionary-segmented run of Thai. An edge is at least `SeamWidth` units and stops at the
  * first cut after that; only text with no cut for `MaxEdgeWidth` units is cut where it stands, and can then be off by
  * about one per join.
  */
final case class TextSummary(
    counts: TextCounts,
    head: String,
    headCounts: TextCounts,
    tail: String,
    tailCounts: TextCounts,
    // Whether `head` ends, or `tail` starts, at a cut inside the text, rather than being the whole text.
    headClosed: Boolean,
    tailClosed: Boolean
)

object TextSummary:

  val SeamWidth: Int = 32

  /** The longest an edge grows looking for a cut, so a join costs a bounded recount whatever the text. */
  val MaxEdgeWidth: Int = 1024

  private val hyphens: Set[Int] = Set('-', 0x2010, 0x2011)

  private val freeStandingWordBreaks: Set[Int] =
    Set(
      UCharacter.WordBreak.OTHER,
      UCharacter.WordBreak.WSEGSPACE,
      UCharacter.WordBreak.LF,
      UCharacter.WordBreak.NEWLINE
    )

  /** The scripts ICU segments with its Chinese and Japanese dictionary, which reads a whole run. */
  private val dictionaryScripts: Set[Int] = Set(UScript.HAN, UScript.HIRAGANA, UScript.KATAKANA)

  private val joiningWordBreaks: Set[Int] =
    Set(UCharacter.WordBreak.EXTEND, UCharacter.WordBreak.FORMAT, UCharacter.WordBreak.ZWJ)

  private val joiningGraphemeBreaks: Set[Int] = Set(
    UCharacter.GraphemeClusterBreak.EXTEND,
    UCharacter.GraphemeClusterBreak.ZWJ,
    UCharacter.GraphemeClusterBreak.SPACING_MARK
  )

  /** Whether no word or grapheme rule reads across `offset` in `text`: the character before it stands alone under every
    * rule -- whitespace or a word-break `Other` character, which no word rule pairs with its neighbours, and not a
    * hyphen, which word counting pairs (see [[TextCounts]]), nor Thai, Lao, Khmer, Myanmar, ideographs or kana, which a
    * dictionary segments by reading their whole run -- and the character after it attaches to nothing before it.
    */
  private[text] def isCut(text: String, offset: Int): Boolean =
    offset > 0 && offset < text.length && {
      val beforeUnit = text.charAt(offset - 1)
      val afterUnit  = text.charAt(offset)
      if beforeUnit < 0x80 && afterUnit < 0x80 then
        if beforeUnit == '\r' then afterUnit != '\n' else asciiCuts(beforeUnit)
      else
        !(Character.isHighSurrogate(beforeUnit) && Character.isLowSurrogate(afterUnit)) &&
        cutBetween(text.codePointBefore(offset), text.codePointAt(offset))
    }

  /** Whether `before` stands alone under every rule and `after` attaches to nothing before it (see [[isCut]]). A
    * surrogate with no partner here may have one in the text either side of the string it was read from.
    */
  private[text] def cutBetween(before: Int, after: Int): Boolean =
    val unpaired = before < 0x10000 && Character.isSurrogate(before.toChar) ||
      after < 0x10000 && Character.isSurrogate(after.toChar)
    val beforeBreak = UCharacter.getIntPropertyValue(before, UProperty.WORD_BREAK)
    val standsAlone =
      (freeStandingWordBreaks.contains(beforeBreak) ||
        (beforeBreak == UCharacter.WordBreak.CR && after != '\n')) &&
        !hyphens.contains(before) &&
        UCharacter.getIntPropertyValue(before, UProperty.LINE_BREAK) != UCharacter.LineBreak.COMPLEX_CONTEXT &&
        !dictionaryScripts.contains(UScript.getScript(before)) &&
        UCharacter.getIntPropertyValue(before, UProperty.GRAPHEME_CLUSTER_BREAK) !=
        UCharacter.GraphemeClusterBreak.PREPEND
    !unpaired && standsAlone &&
    !joiningWordBreaks.contains(UCharacter.getIntPropertyValue(after, UProperty.WORD_BREAK)) &&
    !joiningGraphemeBreaks.contains(UCharacter.getIntPropertyValue(after, UProperty.GRAPHEME_CLUSTER_BREAK))

  // Ordinary text is ASCII almost everywhere, so its cuts are read from a table of the same rule: no ASCII character
  // attaches backwards, so whether a cut falls after one depends on that character alone, bar CR before LF.
  private val asciiCuts: IArray[Boolean] = IArray.tabulate(0x80)(unit => cutBetween(unit, 'a'))

  /** Where `text`'s head ends: the first cut at least `SeamWidth` in, or `MaxEdgeWidth` in when there is none before.
    */
  private def headEnd(text: String, from: Int = SeamWidth): Option[Int] =
    val until = math.min(text.length, MaxEdgeWidth + 1)
    @tailrec def scan(offset: Int): Int =
      if offset >= until then -1 else if isCut(text, offset) then offset else scan(offset + 1)
    val found = scan(math.max(from, SeamWidth))
    if found >= 0 then Some(found) else Option.when(text.length > MaxEdgeWidth)(MaxEdgeWidth)

  /** Where `text`'s tail starts: the last cut at least `SeamWidth` from its end, or `MaxEdgeWidth` from it. */
  private def tailStart(text: String): Option[Int] =
    val first = math.max(1, text.length - MaxEdgeWidth)
    @tailrec def scan(offset: Int): Int =
      if offset < first then -1 else if isCut(text, offset) then offset else scan(offset - 1)
    val found = scan(text.length - SeamWidth)
    if found >= 0 then Some(found) else Option.when(text.length > MaxEdgeWidth)(first)

  def of(text: String): TextSummary =
    val counts             = TextCounts.of(text)
    val (head, headClosed) = headEnd(text).fold((text, false))(end => (text.take(end), true))
    val (tail, tailClosed) = tailStart(text).fold((text, false))(start => (text.drop(start), true))
    TextSummary(
      counts,
      head,
      if headClosed then TextCounts.of(head) else counts,
      tail,
      if tailClosed then TextCounts.of(tail) else counts,
      headClosed,
      tailClosed
    )

  def join(left: TextSummary, right: TextSummary): TextSummary =
    if left.head.isEmpty then right
    else if right.head.isEmpty then left
    else
      val seam = TextCounts.of(left.tail + right.head) - left.tailCounts - right.headCounts
      // An open edge is the whole of its side, so the joined edge is searched for a cut across the join too.
      val (head, headCounts, headClosed) =
        if left.headClosed then (left.head, left.headCounts, true)
        else
          val joined = left.head + right.head
          headEnd(joined, from = left.head.length)
            .fold(edged(joined, right.headClosed))(end => edged(joined.take(end), true))
      val (tail, tailCounts, tailClosed) =
        if right.tailClosed then (right.tail, right.tailCounts, true)
        else
          val joined = left.tail + right.tail
          tailStart(joined).fold(edged(joined, left.tailClosed))(start => edged(joined.drop(start), true))
      TextSummary(left.counts + right.counts + seam, head, headCounts, tail, tailCounts, headClosed, tailClosed)

  private def edged(edge: String, closed: Boolean): (String, TextCounts, Boolean) =
    (edge, TextCounts.of(edge), closed)
