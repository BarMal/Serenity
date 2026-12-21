package com.serenity.spellcheck

import java.util.Locale

import com.serenity.config.SpellCheckDictionaryFingerprint

/** Immutable, already-loaded dictionary data that pure analysis (`SpellChecker.analyzeText`,
  * `SpellChecker.refreshDiagnostics`) consumes. Building one performs no filesystem IO; only `DictionaryLoader` does.
  *
  * This is the contract between the two halves of the package: `DictionaryLoader` is the only producer, `SpellChecker`
  * the only consumer. It lives here rather than nested in either so neither has to reach into the other to name it.
  *
  * `iconv`/`oconv` are the merged Hunspell ICONV/OCONV conversion tables (issue #1182) across every loaded dictionary,
  * applied respectively to words before dictionary lookup and to REP-based suggestions before display.
  *
  * `compoundRules`/`compoundMin`/`compoundWordFlags` (issue #1187) back Hunspell COMPOUNDRULE matching: the raw
  * `COMPOUNDRULE` pattern strings, the merged `COMPOUNDMIN` (minimum compound-member length, default 3), and every
  * dictionary word's flags keyed by its `DictionaryWord.normalize`d text -- the shape `HunspellCompoundMatcher.matches`
  * needs to recognize an unmatched word as a valid compound without re-reading the filesystem.
  *
  * `compoundCandidateIndex` (issue #1445) is `compoundWordFlags` bucketed by first character for `matches`'s candidate
  * lookups -- built once here by `DictionaryLoader.loadSnapshot`, mirroring `compoundFlagTrie` below, so
  * `HunspellCompoundMatcher.matches` never rebuilds it per check (it previously did, on every call, which
  * `SpellChecker.isAccepted` makes once per unrecognized word in a document). Empty on every dictionary that declares
  * no COMPOUNDRULE.
  *
  * `compoundFlag`/`compoundBeginFlag`/`compoundMiddleFlag`/`compoundEndFlag`/`compoundWordMax`/`compoundFlagTrie`
  * (issue #1198) back Hunspell's free-form COMPOUNDFLAG compounding: the (first-declared, across merged dictionaries)
  * flag letters marking a word eligible as a general or positionally-restricted compound member, the merged
  * `COMPOUNDWORDMAX` (`None` means hunspell's documented default of unlimited), and a trie over every word carrying any
  * of those flags -- built once here by `DictionaryLoader.loadSnapshot` so `HunspellFreeCompoundMatcher.matches` never
  * rebuilds it per check. Empty/`None` on every dictionary that declares no free-form compounding, in which case
  * `HunspellFreeCompoundMatcher.matches` returns `false` immediately.
  *
  * `compoundCheckRules` (issue #1198, PR 2 of 2) merges the `CHECKCOMPOUND*`/`SIMPLIFIEDTRIPLE`/`CHECKCOMPOUNDPATTERN`
  * boundary-validation directives across every loaded dictionary (booleans OR'd, patterns concatenated) --
  * `HunspellFreeCompoundMatcher.matches` applies them to each adjacent pair of members in a segmentation it finds,
  * using `words`/`replacements`/`compoundWordFlags` above for the standalone-word and pattern-reconstruction lookups
  * `CHECKCOMPOUNDREP`/`CHECKCOMPOUNDPATTERN` need.
  *
  * `words` holds only the words with no dictionary file behind them (the configured extra words and the built-in
  * fallback lists); a dictionary's own words stay as stems in `stems` and are recognised by stripping affixes at lookup
  * time (#1939), so memory follows the number of `.dic` entries rather than the number of forms they generate.
  * `tryCharacters` is the `.aff` `TRY` string, the letters suggestion search draws insertions and substitutions from.
  * `breaksAtHyphens` is false only for a dictionary that says `BREAK 0`: otherwise a hyphenated word is right when each
  * of its parts is.
  *
  * `missingDictionary` (#1680) is the notice to show, once, naming each configured language with no dictionary. When no
  * word list at all resolved, checking prose against an empty list would flag every word, so analysis flags none and
  * this is shown instead; when some language resolved, the others are named but the resolved ones are still checked.
  */
final case class DictionaryContext(
    words: Set[String],
    replacements: Map[String, List[String]],
    failures: List[String],
    iconv: List[(String, String)] = Nil,
    oconv: List[(String, String)] = Nil,
    compoundRules: List[String] = Nil,
    compoundMin: Int = 3,
    compoundWordFlags: Map[String, Set[String]] = Map.empty,
    compoundCandidateIndex: CompoundCandidateIndex = CompoundCandidateIndex.empty,
    compoundFlag: Option[String] = None,
    compoundBeginFlag: Option[String] = None,
    compoundMiddleFlag: Option[String] = None,
    compoundEndFlag: Option[String] = None,
    compoundWordMax: Option[Int] = None,
    compoundFlagTrie: CompoundTrie = CompoundTrie.empty,
    compoundCheckRules: CompoundCheckRules = CompoundCheckRules.empty,
    missingDictionary: Option[String] = None,
    stems: List[AffixedWordList] = Nil,
    tryCharacters: String = "",
    breaksAtHyphens: Boolean = true
):

  /** The ideographic and syllabic scripts this dictionary has letters of, which are then checked rather than skipped.
    */
  lazy val declaredUncoveredScripts: Set[java.lang.Character.UnicodeScript] =
    CheckableScripts.declaredBy(tryCharacters +: words.toList)

  /** Whether `word` (already `DictionaryWord.normalize`d) is a dictionary word or an affixed form of one. */
  def knows(word: String): Boolean = words.contains(word) || stems.exists(_.contains(word))

/** The result of one explicit dictionary-discovery pass: the loaded words/replacements/failures plus the on-disk
  * fingerprints that produced them. Obtain one via `DictionaryLoader.loadSnapshot`, called from `IO.blocking`, then
  * thread it into `SpellChecker.refreshDiagnostics`/`analysisFingerprints`/`applyIfCurrent` so those stay pure.
  */
final case class DictionarySnapshot(
    context: DictionaryContext,
    fingerprints: List[SpellCheckDictionaryFingerprint]
)

object DictionarySnapshot:

  /** What an analysis with no buffer to check runs against: nothing reads a word from it (#2422). */
  val unloaded: DictionarySnapshot = DictionarySnapshot(DictionaryContext(Set.empty, Map.empty, Nil), Nil)

/** The canonical form every word takes before it is used as a dictionary key.
  *
  * Every producer and consumer of `DictionaryContext` must agree on this single function or lookups silently miss: it
  * keys the accepted-word set, REP replacement sources, and COMPOUNDRULE member flags on the loading side, and the
  * checked word on the analysis side.
  */
object DictionaryWord:

  def normalize(word: String): String =
    word.toLowerCase(Locale.ROOT)
