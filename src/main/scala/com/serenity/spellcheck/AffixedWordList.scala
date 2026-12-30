package com.serenity.spellcheck

import java.util.regex.Pattern

import scala.annotation.tailrec
import scala.util.control.NonFatal

/** One PFX/SFX rule prepared for reverse application: `condition` is compiled once at load, and `None` stands for
  * hunspell's always-true `.` condition. `plain` is the same condition read without the expression, where it is in
  * hunspell's plain grammar (#3225); the expression stays for the rest, and for text with surrogate pairs, where it
  * reads code points rather than characters.
  */
final private[spellcheck] case class PreparedAffix(
    flag: String,
    strip: String,
    append: String,
    condition: Option[Pattern],
    combineable: Boolean,
    continuationFlags: Set[String],
    plain: Option[AffixCondition] = None
):

  private val readPlainly = condition.isEmpty || (plain.isDefined && !AffixedWordList.hasSurrogate(strip))

  def conditionHolds(word: String): Boolean =
    if readPlainly && !AffixedWordList.hasSurrogate(word) then plain.forall(_.holdsFor(word))
    else condition.forall(_.matcher(word).matches)

  /** [[conditionHolds]] of the base this affix leaves of `word` cut at `cut` -- for a suffix, `word` up to `cut` then
    * the strip text; for a prefix, the strip text then `word` from `cut` -- read in place when it can be.
    */
  def conditionHoldsCut(word: String, cut: Int, wordHasSurrogate: Boolean, suffix: Boolean): Boolean =
    condition match
      case None => true
      case Some(pattern) =>
        plain match
          case Some(test) if readPlainly && !wordHasSurrogate =>
            if suffix then test.holdsWithin(word, 0, cut, strip) else test.holdsWithin(word, cut, word.length, strip)
          case _ => pattern.matcher(AffixedWordList.baseOf(this, word, cut, suffix)).matches

/** A Hunspell `.dic` word list kept as stems and recognised by stripping affixes at lookup time (#1939), rather than
  * expanded into every surface form at load. Memory then grows with the number of stems instead of the number of forms
  * they generate, and a suffix whose continuation class grants a second suffix (hunspell's twofold suffixes) is
  * recognised without enumerating the product.
  *
  * `stems` maps each normalized stem to the flag set of every `.dic` entry spelled that way; homonyms stay separate so
  * one entry's NEEDAFFIX or ONLYINCOMPOUND flag cannot hide another's bare form.
  */
final private[spellcheck] class AffixedWordList(
    val stems: Map[String, List[Set[String]]],
    suffixesByAppend: Map[String, List[PreparedAffix]],
    prefixesByAppend: Map[String, List[PreparedAffix]],
    needAffixFlag: Option[String],
    circumfixFlag: Option[String],
    onlyInCompoundFlag: Option[String],
    noSuggestFlag: Option[String]
):

  private val suffixTrie = AffixTrie(suffixesByAppend, fromEnd = true)
  private val prefixTrie = AffixTrie(prefixesByAppend, fromEnd = false)

  def contains(word: String): Boolean =
    word.nonEmpty &&
      (isBareStem(word) || viaSuffix(word) || viaPrefix(word) || viaPrefixThenSuffix(word) || viaCircumfixChain(word))

  def isEmpty: Boolean = stems.isEmpty

  def size: Int = stems.size

  /** Suggestible stems bucketed by length, each with the set of letters it uses as a bit mask, built on first use: only
    * suggestion search needs it, so a session that never asks for one never pays for it.
    */
  private lazy val suggestibleStemsByLength: Map[Int, (Vector[String], Array[Int])] =
    stems.iterator
      .collect { case (stem, entries) if entries.exists(flags => !noSuggestFlag.exists(flags.contains)) => stem }
      .toVector
      .groupBy(_.length)
      .view
      .mapValues(bucket => (bucket, bucket.map(AffixedWordList.letterMask).toArray))
      .toMap

  /** Builds the suggestion index now rather than on the first request, for callers with idle time to spend. */
  def prepareSuggestions(): Unit =
    val _ = suggestibleStemsByLength

  /** False only for a word the dictionary marks NOSUGGEST (offensive or obsolete), which is still accepted when typed.
    */
  def isSuggestible(word: String): Boolean =
    stems.get(word).forall(_.exists(flags => !noSuggestFlag.exists(flags.contains)))

  /** Stems within `maxDistance` Damerau-Levenshtein edits of `word`, nearest first, ties broken alphabetically. An edit
    * changes at most two of the letters a word uses, which rules most stems out with a single integer comparison before
    * any distance is computed.
    */
  def nearStems(word: String, maxDistance: Int): List[(String, Int)] =
    val wordMask = AffixedWordList.letterMask(word)
    ((word.length - maxDistance) to (word.length + maxDistance)).iterator
      .flatMap(length => suggestibleStemsByLength.get(length))
      .flatMap { (bucket, masks) =>
        bucket.indices.iterator
          .filter(index => Integer.bitCount(masks(index) ^ wordMask) <= 2 * maxDistance)
          .flatMap(index => EditDistance.within(word, bucket(index), maxDistance).map(bucket(index) -> _))
      }
      .toList
      .sortBy((stem, distance) => (distance, stem))

  /** Each way `word` could be a stem plus one suffix, ignoring whether the stem exists: the bases a misspelling's
    * correction should be searched among, to be re-suffixed once corrected.
    */
  def suffixSplits(word: String): List[(PreparedAffix, String)] =
    suffixCuts(word, suffixTrie, 0, Nil).reverse.collect {
      case (affix, cut) if standalone(affix) => affix -> AffixedWordList.baseOf(affix, word, cut, suffix = true)
    }

  /** Every suffix `word` could end with and where it starts, shortest first, newest at the head of `found`. */
  @tailrec
  private def suffixCuts(
    word: String,
    node: AffixTrie,
    depth: Int,
    found: List[(PreparedAffix, Int)]
  ): List[(PreparedAffix, Int)] =
    if node.isEmpty then found
    else
      val cut  = word.length - depth
      val here = node.affixes.filter(affix => cut + affix.strip.length > 0).map(_ -> cut).reverse ::: found
      if depth == word.length then here else suffixCuts(word, node.child(word.charAt(cut - 1)), depth + 1, here)

  /** `stem` with `affix` applied if `stem` can take it, which is what `contains` would accept. */
  def withSuffix(stem: String, affix: PreparedAffix): Option[String] =
    Option.when(stem.endsWith(affix.strip) && affix.conditionHolds(stem) && stemCarries(stem, affix.flag)) {
      stem.dropRight(affix.strip.length) + affix.append
    }

  private def inCompoundsOnly(flags: Set[String]): Boolean = onlyInCompoundFlag.exists(flags.contains)

  private def isBareStem(word: String): Boolean =
    stems.getOrElse(word, Nil).exists(flags => !inCompoundsOnly(flags) && !needAffixFlag.exists(flags.contains))

  private def stemCarries(stem: String, flag: String): Boolean =
    stems.getOrElse(stem, Nil).exists(flags => !inCompoundsOnly(flags) && flags.contains(flag))

  private def stemCarriesBoth(stem: String, first: String, second: String): Boolean =
    stems
      .getOrElse(stem, Nil)
      .exists(flags => !inCompoundsOnly(flags) && flags.contains(first) && flags.contains(second))

  private def isCircumfix(affix: PreparedAffix): Boolean = circumfixFlag.exists(affix.continuationFlags.contains)

  private def isOnlyInCompound(affix: PreparedAffix): Boolean =
    onlyInCompoundFlag.exists(affix.continuationFlags.contains)

  private def standalone(affix: PreparedAffix): Boolean = !isCircumfix(affix) && !isOnlyInCompound(affix)

  /** Whether `test` holds of some suffix `word` could end with, given where in `word` it starts. Suffixes are tried
    * shortest first; a base must keep at least one character.
    */
  private def existsSuffix(word: String)(test: (PreparedAffix, Int) => Boolean): Boolean =
    @tailrec
    def walk(node: AffixTrie, depth: Int): Boolean =
      !node.isEmpty && (
        anyAffix(node.affixes, word.length - depth, word.length - depth, test) ||
          (depth < word.length && walk(node.child(word.charAt(word.length - 1 - depth)), depth + 1))
      )
    walk(suffixTrie, 0)

  /** [[existsSuffix]] for the prefixes `word` could start with, given where in `word` each ends. */
  private def existsPrefix(word: String)(test: (PreparedAffix, Int) => Boolean): Boolean =
    @tailrec
    def walk(node: AffixTrie, depth: Int): Boolean =
      !node.isEmpty && (
        anyAffix(node.affixes, depth, word.length - depth, test) ||
          (depth < word.length && walk(node.child(word.charAt(depth)), depth + 1))
      )
    walk(prefixTrie, 0)

  /** Whether `test` holds of an affix of `affixes` cut at `cut` whose base, `kept` characters of the word and its strip
    * text, is not empty.
    */
  @tailrec
  private def anyAffix(
    affixes: List[PreparedAffix],
    cut: Int,
    kept: Int,
    test: (PreparedAffix, Int) => Boolean
  ): Boolean =
    affixes match
      case affix :: rest => (kept + affix.strip.length > 0 && test(affix, cut)) || anyAffix(rest, cut, kept, test)
      case Nil           => false

  private def viaSuffix(word: String): Boolean =
    val surrogate = AffixedWordList.hasSurrogate(word)
    existsSuffix(word) { (outer, cut) =>
      !isOnlyInCompound(outer) && outer.conditionHoldsCut(word, cut, surrogate, suffix = true) && {
        val base = AffixedWordList.baseOf(outer, word, cut, suffix = true)
        (standalone(outer) && stemCarries(base, outer.flag)) || viaInnerSuffix(base, outer)
      }
    }

  /** Hunspell's twofold suffixes: `base` is itself a suffixed form whose suffix grants `outer`'s flag. */
  private def viaInnerSuffix(base: String, outer: PreparedAffix): Boolean =
    standalone(outer) && {
      val surrogate = AffixedWordList.hasSurrogate(base)
      existsSuffix(base) { (inner, cut) =>
        inner.continuationFlags.contains(outer.flag) && standalone(inner) &&
        inner.conditionHoldsCut(base, cut, surrogate, suffix = true) &&
        stemCarries(AffixedWordList.baseOf(inner, base, cut, suffix = true), inner.flag)
      }
    }

  private def viaPrefix(word: String): Boolean =
    val surrogate = AffixedWordList.hasSurrogate(word)
    existsPrefix(word) { (prefix, cut) =>
      standalone(prefix) && prefix.conditionHoldsCut(word, cut, surrogate, suffix = false) &&
      stemCarries(AffixedWordList.baseOf(prefix, word, cut, suffix = false), prefix.flag)
    }

  private def viaPrefixThenSuffix(word: String): Boolean =
    val surrogate = AffixedWordList.hasSurrogate(word)
    existsPrefix(word) { (prefix, prefixCut) =>
      prefix.combineable && !isOnlyInCompound(prefix) &&
      prefix.conditionHoldsCut(word, prefixCut, surrogate, suffix = false) && {
        val suffixed  = AffixedWordList.baseOf(prefix, word, prefixCut, suffix = false)
        val surrogate = AffixedWordList.hasSurrogate(suffixed)
        existsSuffix(suffixed) { (suffix, cut) =>
          suffix.combineable && !isOnlyInCompound(suffix) && isCircumfix(prefix) == isCircumfix(suffix) &&
          suffix.conditionHoldsCut(suffixed, cut, surrogate, suffix = true) &&
          stemCarriesBoth(AffixedWordList.baseOf(suffix, suffixed, cut, suffix = true), prefix.flag, suffix.flag)
        }
      }
    }

  /** CIRCUMFIX pairs where only one half is on the stem and the other is granted by that half's continuation class. */
  private def viaCircumfixChain(word: String): Boolean =
    circumfixFlag.isDefined && {
      val surrogate = AffixedWordList.hasSurrogate(word)
      existsPrefix(word) { (prefix, prefixCut) =>
        isCircumfix(prefix) && !isOnlyInCompound(prefix) &&
        prefix.conditionHoldsCut(word, prefixCut, surrogate, suffix = false) && {
          val suffixed  = AffixedWordList.baseOf(prefix, word, prefixCut, suffix = false)
          val surrogate = AffixedWordList.hasSurrogate(suffixed)
          existsSuffix(suffixed) { (suffix, cut) =>
            isCircumfix(suffix) && !isOnlyInCompound(suffix) &&
            suffix.conditionHoldsCut(suffixed, cut, surrogate, suffix = true) && {
              val stem = AffixedWordList.baseOf(suffix, suffixed, cut, suffix = true)
              (suffix.continuationFlags.contains(prefix.flag) && stemCarries(stem, suffix.flag)) ||
              (prefix.continuationFlags.contains(suffix.flag) && stemCarries(stem, prefix.flag))
            }
          }
        }
      }
    }

private[spellcheck] object AffixedWordList:

  def hasSurrogate(text: String): Boolean =
    @tailrec
    def from(at: Int): Boolean = at < text.length && (Character.isSurrogate(text.charAt(at)) || from(at + 1))
    from(0)

  /** The base `affix` leaves of `word` cut at `cut`: for a suffix, `word` up to `cut` then the strip text; for a
    * prefix, the strip text then `word` from `cut`.
    */
  def baseOf(affix: PreparedAffix, word: String, cut: Int, suffix: Boolean): String =
    if suffix then if affix.strip.isEmpty then word.substring(0, cut) else word.substring(0, cut).concat(affix.strip)
    else if affix.strip.isEmpty then word.substring(cut)
    else affix.strip.concat(word.substring(cut))

  val empty: AffixedWordList = build(Iterator.empty, HunspellAffixRules.empty)

  /** The letters of `word` as bits: a to z one each, every other character folded onto six more. Folding only ever
    * merges bits, so two words an edit apart never differ in more than the two bits an edit can change.
    */
  def letterMask(word: String): Int =
    word.foldLeft(0) { (mask, char) =>
      mask | (1 << (if char >= 'a' && char <= 'z' then char - 'a' else 26 + char.toInt % 6))
    }

  def build(entries: Iterator[HunspellEntry], rules: HunspellAffixRules): AffixedWordList =
    val stems = stemTable(entries)
    new AffixedWordList(
      stems,
      prepare(rules.suffixes, suffix = true).groupBy(_.append),
      prepare(rules.prefixes, suffix = false).groupBy(_.append),
      rules.needAffixFlag,
      rules.circumfixFlag,
      rules.onlyInCompoundFlag,
      rules.noSuggestFlag
    )

  /** One pass over the entries, because a dictionary has ~100k of them and every intermediate collection is paid per
    * entry at launch. A dictionary has a few hundred distinct flag sets across those entries; sharing them is most of
    * the saving. The two maps are mutable but never leave this method.
    */
  private def stemTable(entries: Iterator[HunspellEntry]): Map[String, List[Set[String]]] =
    val sharedFlagSets = new java.util.HashMap[Set[String], Set[String]]()
    val grouped        = new java.util.HashMap[String, List[Set[String]]]()
    entries.foreach { entry =>
      val flags = sharedFlagSets.computeIfAbsent(entry.flags, identity)
      val _ = grouped.merge(DictionaryWord.normalize(entry.word), List(flags), (earlier, added) => earlier ::: added)
    }
    val table = Map.newBuilder[String, List[Set[String]]]
    grouped.forEach { (stem, flagSets) =>
      val _ = table += stem -> flagSets
    }
    table.result()

  private def prepare(rules: Map[String, List[HunspellAffixRule]], suffix: Boolean): List[PreparedAffix] =
    rules.toList.flatMap { (flag, flagRules) =>
      flagRules.map { rule =>
        PreparedAffix(
          flag,
          DictionaryWord.normalize(rule.strip),
          DictionaryWord.normalize(rule.append),
          compileCondition(rule.condition, suffix),
          rule.combineable,
          rule.continuationFlags,
          Option.when(rule.condition != ".")(AffixCondition.parse(rule.condition, suffix)).flatten
        )
      }
    }

  // Stems are lower-cased, so conditions match case-insensitively. An unparsable condition never matches, as it never
  // did when conditions were compiled per expansion.
  private def compileCondition(condition: String, suffix: Boolean): Option[Pattern] =
    Option.when(condition != ".") {
      val anchored = if suffix then s".*(?:$condition)" else s"(?:$condition).*"
      try Pattern.compile(anchored, Pattern.DOTALL | Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE)
      catch case NonFatal(_) => Pattern.compile("(?!)")
    }
