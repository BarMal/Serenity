package com.serenity.command

import java.util.Locale
import java.util.regex.Pattern

/** Search-matching and ranking helpers for the palette and settings search. Split out of `CommandRunner`'s companion
  * object to keep both under the architecture size targets -- see `CommandRunner`'s doc.
  */
private[command] object CommandRunnerSearch:

  private[command] val MaximumSettingSearchResults = 10

  private val NonAlphanumericRun: Pattern = Pattern.compile("[^\\p{L}\\p{N}]+")

  /** Settings are searched only from three letters on; a shorter query leaves the groups listed as they were. */
  private[command] def searchesSettings(term: String): Boolean =
    normalizedSearchTerm(term).length >= 3

  private[command] def normalizedSearchTerm(term: String): String =
    val unquoted = term.trim.stripPrefix("\"").stripSuffix("\"").toLowerCase(Locale.ROOT)
    NonAlphanumericRun.matcher(unquoted).replaceAll(" ").trim

  private[command] def isExactSettingsTarget(item: CommandSurfaceItem, term: String): Boolean =
    item match
      case item: CommandSurfaceItem.SettingSearchItem =>
        val label = normalizedSearchTerm(item.label)
        val id    = normalizedSearchTerm(item.targetItemId)
        label == term || id == term
      case item: CommandSurfaceItem.GroupItem =>
        val label = normalizedSearchTerm(item.label)
        val id    = normalizedSearchTerm(item.id)
        label == term || id == term
      case _ => false

  /** One settings leaf's searchable text, normalised once when the settings index is built rather than per query. */
  final private[command] case class SettingHaystack(
      label: String,
      named: String,
      id: String,
      idWords: Set[String],
      labelAndHint: String,
      everything: String,
      isGenerated: Boolean
  )

  /** A generated row found only in its explanation. An explanation is the config file's own prose, long enough to hold
    * most words, so it counts only when nothing else is found.
    */
  private[command] val LastResortRank = 8

  private[command] object SettingHaystack:

    def of(item: CommandSurfaceItem, breadcrumb: String): SettingHaystack =
      val label       = normalizedSearchTerm(itemLabel(item))
      val keywords    = normalizedSearchTerm(keywordsOf(item.id))
      val named       = s"$label $keywords".trim
      val isGenerated = CommandRunnerSettingsGenerated.isRowId(item.id)
      // A generated row's key is its config path; only the last part, which its name comes from, is ever shown.
      val id    = normalizedSearchTerm(if isGenerated then item.id.split('.').last else item.id)
      val scope = normalizedSearchTerm(breadcrumb)
      val hint  = normalizedSearchTerm(itemHint(item).getOrElse(""))
      SettingHaystack(
        label,
        named,
        id,
        id.split(' ').toSet,
        s"$named $hint",
        s"$named $id $scope $hint",
        isGenerated
      )

  /** Words people use for a setting that neither its label nor its hint does, matched as part of its name. */
  private val searchKeywords: Map[String, String] =
    val proseTypeface = "prose body text writing serif typeface"
    Map("settings-prose-font" -> proseTypeface, "text-font" -> proseTypeface)

  private[command] def keywordsOf(id: String): String = searchKeywords.getOrElse(id, "")

  /** `terms` is `term` split on spaces, passed in so a query splits once rather than once per leaf. */
  private[command] def settingSearchRank(haystack: SettingHaystack, term: String, terms: List[String]): Option[Int] =
    // issue #1549: an item's hint (rendered next to it, e.g. "also controls how many command runner/palette items
    // are visible at once") is real, user-facing text describing what the setting does, but was silently excluded
    // from this rank -- a query for exactly the words a hint uses to describe a setting (when its label/id/breadcrumb
    // don't) found nothing. `directItemSearchText`/`directGroupSearchText` already fold hints into the group-level
    // search below; this leaf-level rank now does the same.
    //
    // Label/hint and id/scope are scored separately, not merged into one haystack: a keymap row's `id` is namespaced
    // by its binding context (e.g. `keymap-command-runner-delete_backward`, where "command-runner" names the context
    // a Delete Word Backward binding fires in, not what the row is about) -- that naming convention alone let a query
    // for "command runner" match a wall of unrelated key bindings ahead of Interface Density, whose *hint* actually
    // describes the command runner/palette's visible-item count. A match against the human-facing label/hint is real
    // relevance; a match that only exists via id/breadcrumb namespacing is a weaker, tie-breaking signal.
    //
    // A name counts before an id, and both before a description. The path (id and breadcrumb) helps only a search of
    // two or more words, and only once one of them is in the name: "look corner" narrows to UI Corner Radius, while
    // "look" alone does not list every setting under Look.
    def allMatch(text: String) = terms.nonEmpty && terms.forall(text.contains)
    def narrowedByPath = terms.sizeIs > 1 && terms.exists(haystack.named.contains) && allMatch(haystack.everything)
    // Whole words only: an id's namespace ("keymap-...") would otherwise answer for "key".
    def idHasEveryWord = terms.nonEmpty && terms.forall(haystack.idWords.contains)
    if haystack.label == term then Some(0)
    else if haystack.label.startsWith(term) then Some(1)
    else if allMatch(haystack.named) then Some(if haystack.isGenerated then 3 else 2)
    else if haystack.id == term then Some(4)
    else if idHasEveryWord then Some(5)
    else if haystack.isGenerated then Option.when(allMatch(haystack.labelAndHint) || narrowedByPath)(LastResortRank)
    else if narrowedByPath then Some(6)
    else if allMatch(haystack.labelAndHint) then Some(7)
    else None

  private[command] def itemLabel(item: CommandSurfaceItem): String =
    item match
      case CommandSurfaceItem.CommandItem(command, _) => command.label
      case item: CommandSurfaceItem.OptionItem        => item.label
      case item: CommandSurfaceItem.ToggleItem        => item.label
      case item: CommandSurfaceItem.InputItem         => item.label
      case item: CommandSurfaceItem.SettingSearchItem => item.label
      case item: CommandSurfaceItem.GroupItem         => item.label

  private[command] def itemHint(item: CommandSurfaceItem): Option[String] =
    item match
      case item: CommandSurfaceItem.OptionItem        => item.hint
      case item: CommandSurfaceItem.ToggleItem        => item.hint
      case item: CommandSurfaceItem.InputItem         => Some(item.hint)
      case item: CommandSurfaceItem.SettingSearchItem => item.hint
      case item: CommandSurfaceItem.GroupItem         => item.hint
      case _: CommandSurfaceItem.CommandItem          => None

  private[command] def itemEffectiveValue(item: CommandSurfaceItem): Option[String] =
    item match
      case item: CommandSurfaceItem.OptionItem => Some(item.selectedOption)
      case item: CommandSurfaceItem.InputItem  => Some(item.currentValue)
      case _                                   => None

  /** issue #1048: fuzzy score of `term` against one target string, or `None` when it doesn't match at all -- the same
    * shape VS Code/IntelliJ/Raycast-style fuzzy filters use. Case-insensitive. Checked in order, each tier strictly
    * outscoring every tier below it:
    *   1. exact match
    *   2. prefix match
    *   3. contiguous substring match anywhere (earlier, and starting right at a word boundary, scores higher -- "line"
    *      against "toggle-line-numbers" matches here, right after the "-" separator)
    *   4. scattered in-order subsequence match (every character of `term` appears in `target` in order, but not
    *      necessarily touching) -- always the lowest tier, so a real substring match never loses to a scattered one
    * A multi-word `term` is additionally tried as a per-token AND match (tiers 1-4 run independently for each
    * whitespace-separated token, all of which must match somewhere in `target`) and the better of the two wins -- this
    * is what lets a reordered or scattered query like "numbers line" still match "Toggle Line Numbers" even though it
    * is not, as a whole string, an in-order subsequence of the target. This restores the old per-token AND matcher's
    * coverage for multi-word queries without giving up the single whole-string match's scoring. This is the one matcher
    * every search call site in this cluster shares -- `CommandSearcher` (the palette) and `isStrongCommandMatch` below
    * both call this rather than keeping their own separate prefix/contains ladders.
    */
  private[command] def fuzzyScore(term: String, target: String): Option[Double] =
    val needle   = term.trim.toLowerCase(Locale.ROOT)
    val haystack = target.toLowerCase(Locale.ROOT)
    if needle.isEmpty then Some(0.0)
    else
      val wholeQueryScore = singleTermScore(needle, haystack)
      val tokenAndScore   = tokenAndFallbackScore(needle, haystack)
      (wholeQueryScore, tokenAndScore) match
        case (Some(whole), Some(tokenAnd)) => Some(math.max(whole, tokenAnd))
        case (Some(whole), None)           => Some(whole)
        case (None, fallback)              => fallback

  /** Tiers 1-4 of `fuzzyScore` against a single, already-normalized needle (either the whole query, or one token of it
    * in the AND fallback below).
    */
  private def singleTermScore(needle: String, haystack: String): Option[Double] =
    if haystack == needle then Some(1000.0)
    else if haystack.startsWith(needle) then Some(900.0)
    else
      val substringIndex = haystack.indexOf(needle)
      if substringIndex >= 0 then
        val wordBoundary = substringIndex == 0 || !haystack(substringIndex - 1).isLetterOrDigit
        Some(700.0 + (if wordBoundary then 100.0 else 0.0) - substringIndex.toDouble)
      else subsequenceScore(needle, haystack)

  /** issue #1048 regression fix: the whole-query sequence match above requires every character of `needle` to appear in
    * `target` in query order, so a reordered or scattered multi-word query (words present, but not in the order typed)
    * fails it entirely -- the old per-token AND matcher this replaced did not have that limitation. Splits `needle` on
    * whitespace and requires every token to independently match somewhere in `haystack` (AND semantics); `None` if
    * there is only one token (no benefit over the whole-query match) or if any token fails to match at all. The
    * combined score is the mean of the per-token scores, so it can only win over the whole-query score when the latter
    * is `None` or comes from the weaker scattered-subsequence tier.
    */
  private def tokenAndFallbackScore(needle: String, haystack: String): Option[Double] =
    val tokens = needle.split("\\s+").filter(_.nonEmpty).toList
    if tokens.length < 2 then None
    else
      val perTokenScores = tokens.map(token => singleTermScore(token, haystack))
      if perTokenScores.forall(_.isDefined) then Some(perTokenScores.flatten.sum / tokens.length) else None

  /** Greedy scattered-subsequence fallback: every character of `needle` must appear in `haystack` in order (not
    * necessarily contiguous), rewarding an earlier start and any contiguous runs found along the way. Always scores
    * below every tier in `fuzzyScore` above it (all under 700), so it only ever wins when nothing better matched.
    */
  private def subsequenceScore(needle: String, haystack: String): Option[Double] =
    @scala.annotation.tailrec
    def loop(needleIndex: Int, haystackIndex: Int, runLength: Int, score: Double, firstMatch: Int): Option[Double] =
      if needleIndex >= needle.length then Some(200.0 + score - firstMatch.toDouble)
      else if haystackIndex >= haystack.length then None
      else if needle(needleIndex) == haystack(haystackIndex) then
        val nextRun = runLength + 1
        loop(
          needleIndex + 1,
          haystackIndex + 1,
          nextRun,
          score + 1.0 + nextRun.toDouble,
          if firstMatch < 0 then haystackIndex else firstMatch
        )
      else loop(needleIndex, haystackIndex + 1, 0, score, firstMatch)
    loop(0, 0, 0, 0.0, -1)

  /** The characters of `label` that `term` matched, by the same tiers and the same choice between the whole query and
    * its words as [[fuzzyScore]]; empty when `term` does not match `label` (it matched another field). Kept apart from
    * the scorer, which ranks every command on every keystroke and should not build index lists to do it.
    */
  def matchedIndices(term: String, label: String): Vector[Int] =
    val needle   = term.trim.toLowerCase(Locale.ROOT)
    val haystack = label.toLowerCase(Locale.ROOT)
    // A character whose lower case is longer would shift every index after it, so such a label shows no marks.
    if needle.isEmpty || haystack.length != label.length then Vector.empty
    else
      val whole = singleTermMatch(needle, haystack)
      val words = tokenAndMatch(needle, haystack)
      (whole, words) match
        case (Some((wholeScore, wholeIndices)), Some((wordsScore, wordsIndices))) =>
          if wordsScore > wholeScore then wordsIndices else wholeIndices
        case (Some((_, indices)), None) => indices
        case (None, Some((_, indices))) => indices
        case (None, None)               => Vector.empty

  private def singleTermMatch(needle: String, haystack: String): Option[(Double, Vector[Int])] =
    def run(from: Int) = Vector.range(from, from + needle.length)
    if haystack == needle then Some(1000.0 -> run(0))
    else if haystack.startsWith(needle) then Some(900.0 -> run(0))
    else
      val substringIndex = haystack.indexOf(needle)
      if substringIndex >= 0 then
        val wordBoundary = substringIndex == 0 || !haystack(substringIndex - 1).isLetterOrDigit
        Some((700.0 + (if wordBoundary then 100.0 else 0.0) - substringIndex.toDouble) -> run(substringIndex))
      else subsequenceMatch(needle, haystack)

  private def tokenAndMatch(needle: String, haystack: String): Option[(Double, Vector[Int])] =
    val tokens = needle.split("\\s+").filter(_.nonEmpty).toList
    if tokens.length < 2 then None
    else
      val perToken = tokens.map(singleTermMatch(_, haystack))
      Option.when(perToken.forall(_.isDefined)) {
        val matches = perToken.flatten
        (matches.map(_._1).sum / tokens.length) -> matches.flatMap(_._2).distinct.sorted.toVector
      }

  private def subsequenceMatch(needle: String, haystack: String): Option[(Double, Vector[Int])] =
    @scala.annotation.tailrec
    def loop(
      needleIndex: Int,
      haystackIndex: Int,
      runLength: Int,
      score: Double,
      taken: Vector[Int]
    ): Option[(Double, Vector[Int])] =
      if needleIndex >= needle.length then taken.headOption.map(first => (200.0 + score - first.toDouble) -> taken)
      else if haystackIndex >= haystack.length then None
      else if needle(needleIndex) == haystack(haystackIndex) then
        val nextRun = runLength + 1
        loop(needleIndex + 1, haystackIndex + 1, nextRun, score + 1.0 + nextRun.toDouble, taken :+ haystackIndex)
      else loop(needleIndex, haystackIndex + 1, 0, score, taken)
    loop(0, 0, 0, 0.0, Vector.empty)

  private[command] def isStrongCommandMatch(command: Command, term: String): Boolean =
    // A "strong" match is at least a contiguous substring hit (fuzzyScore's tier 3, >= 700) -- a scattered
    // subsequence match exists but is too weak to promote a command above a settings-group breadcrumb match on its
    // own; the exact-match tier in `CommandRunner.visibleItems` already separates out tier 1/2 above this.
    List(command.name, command.label, command.description).flatMap(fuzzyScore(term, _)).exists(_ >= 700.0)

  private[command] def isExactCommandMatch(command: Command, term: String): Boolean =
    val normalizedTerm = normalizedSearchTerm(term)
    normalizedSearchTerm(command.name) == normalizedTerm ||
    normalizedSearchTerm(command.label) == normalizedTerm

  private[command] def directGroupSearchText(group: CommandSurfaceItem.GroupItem): String =
    normalizedSearchTerm(s"${group.id} ${group.label} ${group.hint.getOrElse("")}")

  private[command] def directItemSearchText(item: CommandSurfaceItem): String =
    item match
      case group: CommandSurfaceItem.GroupItem =>
        directGroupSearchText(group)
      case generated if CommandRunnerSettingsGenerated.isRowId(generated.id) =>
        normalizedSearchTerm(itemLabel(generated))
      case other =>
        normalizedSearchTerm(s"${other.id} ${other.searchText}")
