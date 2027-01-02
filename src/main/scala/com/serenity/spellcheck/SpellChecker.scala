package com.serenity.spellcheck

import java.nio.file.Path

import scala.annotation.tailrec

import com.serenity.config.{AppConfig, SpellCheckConfig, SpellCheckDictionaryFingerprint}
import com.serenity.lsp.client.DocumentUri
import com.serenity.lsp.model.*
import com.serenity.state.models.*

/** A flagged word and where it stands: `start` and `end` are columns on `line`. */
final case class Misspelling(line: Int, start: Int, end: Int, word: String)

object SpellChecker:

  val Source: String = "spell-check"

  val UnknownWordCode: String = DiagnosticsEditRemap.WordJudgementCode

  /** Convenience entry point that discovers and loads dictionaries itself -- handy for tests and one-off checks, but it
    * performs filesystem IO synchronously and so must never be called from a pure state method or from inside
    * `Ref.update`. Production analysis instead calls `DictionaryLoader.loadSnapshot` explicitly from `IO.blocking` and
    * passes the resulting `DictionaryContext` into the pure `analyzeText`.
    *
    * `cache` defaults to a fresh, unshared [[DictionaryCache]] (issue #1677): this entry point is documented above as a
    * one-off/test convenience, never a production hot path, so a caller that doesn't care about caching across calls
    * doesn't need to construct or thread one.
    */
  def check(text: String, config: SpellCheckConfig, cache: DictionaryCache = DictionaryCache()): List[Diagnostic] =
    analyzeText(text, config, DictionaryLoader.loadSnapshot(config, cache).context)

  /** Pure: matches `text` against an already-loaded `dictionary`. Performs no filesystem access -- its signature
    * carries no `Path`, so there is nothing here for a future change to accidentally turn into IO.
    */
  def analyzeText(text: String, config: SpellCheckConfig, dictionary: DictionaryContext): List[Diagnostic] =
    val normalized = config.normalized
    if !normalized.enabled then Nil
    else
      // With no dictionary stems and a missing-dictionary notice every word would be flagged; the notice is what tells
      // the writer. A notice alongside stems only names a language that went unserved, so the others are still checked.
      dictionaryLoadDiagnostics(dictionary.failures) ++
        Option
          .when(dictionary.stems.nonEmpty || dictionary.missingDictionary.isEmpty)(
            unknownWordDiagnostics(text, dictionary)
          )
          .toList
          .flatten

  private def unknownWordDiagnostics(text: String, dictionary: DictionaryContext): List[Diagnostic] =
    val accepted = remembering(accepts(_, dictionary))
    ProseTokenizer.lines(text).flatMap(lineDiagnostics(_, dictionary, accepted))

  /** `judge` with each token's answer remembered, for the length of one spell pass: prose repeats its words, and
    * whether the dictionary accepts a token depends only on the token and the dictionary (#3225 item 6).
    */
  private[spellcheck] def remembering(judge: String => Boolean): String => Boolean =
    // Contained mutation (docs/coding-standards.md): one pass builds it, owns it and drops it.
    val known = scala.collection.mutable.HashMap.empty[String, Boolean]
    token => known.getOrElseUpdate(token, judge(token))

  private[spellcheck] def lineDiagnostics(line: ProseLine, dictionary: DictionaryContext): List[Diagnostic] =
    lineDiagnostics(line, dictionary, accepts(_, dictionary))

  /** The spell marks on `line`, judging its words with `accepted`. One pass over the words builds them, since nearly
    * every word is accepted and wrapping each in lists on the way cost a whole check more than its marks did.
    */
  private[spellcheck] def lineDiagnostics(
    line: ProseLine,
    dictionary: DictionaryContext,
    accepted: String => Boolean
  ): List[Diagnostic] =
    def marked(found: List[Diagnostic], word: ProseWord): List[Diagnostic] =
      misspelledParts(line.text, word, dictionary, accepted).foldLeft(found)((marks, part) =>
        unknownWordDiagnostic(line.index, part, dictionary) :: marks
      )
    line.words
      .foldLeft(List.empty[Diagnostic]) { (found, word) =>
        if CheckableScripts.wholly(word) then marked(found, word)
        else CheckableScripts.checkable(word, dictionary.declaredUncoveredScripts).foldLeft(found)(marked)
      }
      .reverse

  /** The parts of `word` to flag: all of it, or, for a hyphenated word that is not itself a dictionary word, only the
    * hyphen-separated parts that are wrong, as hunspell's default `BREAK` does.
    */
  private def misspelledParts(
    line: String,
    word: ProseWord,
    dictionary: DictionaryContext,
    accepted: String => Boolean
  ): List[ProseWord] =
    val sentenceInitial = isSentenceInitial(line, word.start)
    def flagged(part: ProseWord, partSentenceInitial: Boolean): Boolean =
      !accepted(part.text) && !isExemptFromCasing(part.text, partSentenceInitial)
    if !flagged(word, sentenceInitial) then Nil
    else
      ProseTokenizer.hyphenParts(word) match
        case single @ List(_)                 => single
        case _ if !dictionary.breaksAtHyphens => List(word)
        case parts =>
          parts.zipWithIndex.collect { case (part, index) if flagged(part, sentenceInitial && index == 0) => part }

  private def unknownWordDiagnostic(lineIndex: Int, word: ProseWord, dictionary: DictionaryContext): Diagnostic =
    // OCONV (#1182): applied only to generated suggestions, matching hunspell's output-conversion semantics -- the
    // word as typed is shown unconverted in the diagnostic message. Only the REP table's exact entry is looked up here;
    // searching for near spellings (SpellSuggester) waits until a suggestion is asked for.
    val suggestions = dictionary.replacements
      .getOrElse(DictionaryWord.normalize(HunspellFormat.applyConversionTable(word.text, dictionary.iconv)), Nil)
      .map(HunspellFormat.applyConversionTable(_, dictionary.oconv))
    Diagnostic(
      range = LspRange(LspPosition(lineIndex, word.start), LspPosition(lineIndex, word.end)),
      severity = Some(DiagnosticSeverity.Warning),
      message = diagnosticMessage(word.text, suggestions),
      source = Some(Source),
      code = Some(UnknownWordCode)
    )

  /** Pure: recomputes cached diagnostics against an already-loaded `dictionary` snapshot. Callers obtain that snapshot
    * once via `DictionaryLoader.loadSnapshot` inside `IO.blocking`, then pass the same immutable value here -- this
    * method itself never touches the filesystem, so it is safe to call from inside `Ref.update`.
    */
  def refreshDiagnostics(state: AppState, dictionary: DictionarySnapshot): AppState =
    val held    = state.runtime.languageService.diagnosticsState
    val entries = analyzedEntries(state, dictionary)
    val preserved = LineDiagnostics
      .lists(held.diagnostics)
      .view
      .mapValues(_.filterNot(isSpellCheckDiagnostic))
      .filter(_._2.nonEmpty)
      .toMap
    val buffers = buffersByUri(state)
    val refreshed = entries.foldLeft(preserved) {
      case (diagnostics, (uri, entry)) =>
        val visible =
          buffers.get(uri).fold(entry.diagnostics)(withoutIgnored(_, uri, entry.diagnostics, held.spellIgnores))
        if visible.isEmpty then diagnostics else diagnostics + (uri -> visible)
    }
    state.copy(runtime =
      state.runtime.copy(languageService =
        state.runtime.languageService.copy(diagnosticsState =
          held.copy(diagnostics = LineDiagnostics.byDocument(held.diagnostics, refreshed), spellCheckCache = entries)
        )
      )
    )

  /** What a check of `state` against `dictionary` finds, buffer by buffer: the analysis alone, which is all
    * [[applyIfCurrent]] reads from a check run off the dispatcher. An entry still current for its buffer is kept.
    */
  def analyzedEntries(state: AppState, dictionary: DictionarySnapshot): Map[DocumentUri, SpellCheckCacheEntry] =
    val cached = state.runtime.languageService.diagnosticsState.spellCheckCache
    state.persisted.buffers.values.iterator
      .filter(buffer => shouldCheck(buffer, state.persisted.config))
      .map { buffer =>
        val uri         = diagnosticsUri(buffer)
        val spellCheck  = state.persisted.config.languageToolsConfig.spellCheck
        val fingerprint = SpellCheckFingerprint.from(buffer, spellCheck, dictionary.fingerprints)
        uri -> cached
          .get(uri)
          .filter(_.fingerprint == fingerprint)
          .getOrElse(analyzedEntry(buffer, spellCheck, fingerprint, cached.get(uri), dictionary.context))
      }
      .toMap

  /** `buffer`'s diagnostics, starting from `previous` -- what was found when it was last checked -- when only the text
    * has changed since. The same words are flagged as in [[analyzeText]] over the whole text, but a one-character edit
    * reads the line it is on instead of the document.
    */
  private[spellcheck] def analyzedEntry(
    buffer: Buffer,
    config: SpellCheckConfig,
    fingerprint: SpellCheckFingerprint,
    previous: Option[SpellCheckCacheEntry],
    dictionary: DictionaryContext
  ): SpellCheckCacheEntry =
    val loadFailures = dictionaryLoadDiagnostics(dictionary.failures)
    if !config.normalized.enabled then SpellCheckCacheEntry(fingerprint, Nil)
    else if dictionary.missingDictionary.nonEmpty then SpellCheckCacheEntry(fingerprint, loadFailures)
    else
      val reusable = previous.filter(_.fingerprint.sameDictionaryAndConfig(fingerprint))
      val analysis = ParagraphSpellCheck.analyze(
        buffer.document.content,
        reusable.flatMap(_.analysis),
        dictionary,
        for
          entry    <- reusable
          version  <- entry.contentVersion
          analysed <- entry.analysis
          change   <- buffer.document.changeSinceText(version, analysed.content)
        yield change
      )
      SpellCheckCacheEntry(
        fingerprint,
        loadFailures ++ analysis.unknownWords,
        Some(analysis),
        Some(buffer.document.contentVersion)
      )

  /** Whether a check is wanted at all: spell check is on, or marks it made are still to be cleared. */
  def requiresAnalysis(state: AppState): Boolean =
    state.persisted.config.languageToolsConfig.spellCheck.enabled ||
      state.runtime.languageService.diagnosticsState.spellCheckCache.nonEmpty

  /** Whether a document spell check reads, with text in it, has been neither checked nor typed into since it was
    * opened: nothing about its text is waiting to settle, so its first check need not wait out the debounce typing
    * does. An empty document has nothing to mark, so it waits as before.
    */
  def awaitsFirstCheck(state: AppState): Boolean =
    state.persisted.buffers.values.exists(awaitsFirstCheck(state, _))

  /** [[awaitsFirstCheck]] for `buffer` alone. */
  def awaitsFirstCheck(state: AppState, buffer: Buffer): Boolean =
    !buffer.document.isDirty && awaitsWholeCheck(state, buffer)

  /** Whether a document spell check reads, with text in it, has had no whole check posted yet, typed into or not: what
    * its preview shows until one is.
    */
  def awaitsWholeCheck(state: AppState, buffer: Buffer): Boolean =
    shouldCheck(buffer, state.persisted.config) && buffer.document.content.weight > 0 &&
      !state.runtime.languageService.diagnosticsState.spellCheckCache.contains(diagnosticsUri(buffer))

  /** Whether any buffer would be checked, so an analysis needs a dictionary at all. */
  def needsDictionary(state: AppState): Boolean =
    state.persisted.buffers.values.exists(buffer => shouldCheck(buffer, state.persisted.config))

  def analysisFingerprints(
    state: AppState,
    dictionaryFingerprints: List[SpellCheckDictionaryFingerprint]
  ): Map[DocumentUri, SpellCheckFingerprint] =
    state.persisted.buffers.values
      .filter(buffer => shouldCheck(buffer, state.persisted.config))
      .map(buffer =>
        diagnosticsUri(buffer) -> SpellCheckFingerprint
          .from(buffer, state.persisted.config.languageToolsConfig.spellCheck, dictionaryFingerprints)
      )
      .toMap

  /** Pure: publishes what `analyzed` found onto `current`, buffer by buffer. A buffer unchanged since the analysis
    * (`expected`) shows its result as found. One edited meanwhile shows the result moved through the edits made since,
    * and keeps the entry for the next check to continue from, so typing never discards a finished analysis; one whose
    * dictionary or config changed keeps what it showed. `dictionaryFingerprints` is the same precomputed value used to
    * build `expected`, not re-read here -- this is what makes the comparison safe to run from inside `Ref.update`.
    */
  def applyIfCurrent(
    current: AppState,
    analyzedCache: Map[DocumentUri, SpellCheckCacheEntry],
    expected: Map[DocumentUri, SpellCheckFingerprint],
    dictionaryFingerprints: List[SpellCheckDictionaryFingerprint]
  ): AppState =
    published(current, analyzedCache, expected, dictionaryFingerprints, windowed = true)

  /** [[applyIfCurrent]] rebuilding every document's diagnostics whole: what a windowed publish must equal. */
  private[spellcheck] def fullyPublished(
    current: AppState,
    analyzedCache: Map[DocumentUri, SpellCheckCacheEntry],
    expected: Map[DocumentUri, SpellCheckFingerprint],
    dictionaryFingerprints: List[SpellCheckDictionaryFingerprint]
  ): AppState =
    published(current, analyzedCache, expected, dictionaryFingerprints, windowed = false)

  private def published(
    current: AppState,
    analyzedCache: Map[DocumentUri, SpellCheckCacheEntry],
    expected: Map[DocumentUri, SpellCheckFingerprint],
    dictionaryFingerprints: List[SpellCheckDictionaryFingerprint],
    windowed: Boolean
  ): AppState =
    val now       = analysisFingerprints(current, dictionaryFingerprints)
    val held      = current.runtime.languageService.diagnosticsState
    val buffers   = if now == expected then Map.empty else buffersByUri(current)
    val unignored = held.spellIgnores == SpellIgnores.empty
    val windows: Map[DocumentUri, (LineDiagnostics.Carry, SpellCheckCacheEntry)] =
      if !windowed || !unignored then Map.empty
      else
        now.flatMap { (uri, fingerprint) =>
          for
            entry <- analyzedCache.get(uri)
            shown <- held.diagnostics.get(uri)
            base  <- held.spellBases.get(uri)
            if base.shown eq shown
            carry <- WindowedSpellPublish.published(
              shown,
              base,
              entry,
              if expected.get(uri).contains(fingerprint) then Some(None)
              else sinceCheck(entry, fingerprint, buffers.get(uri)).map(Some(_))
            )
          yield uri -> (carry, entry)
        }
    val published: Map[DocumentUri, (List[Diagnostic], SpellCheckCacheEntry)] =
      (now -- windows.keySet).flatMap { (uri, fingerprint) =>
        analyzedCache
          .get(uri)
          .flatMap(entry =>
            if expected.get(uri).contains(fingerprint) then Some(entry.diagnostics -> entry)
            else movedToCurrent(entry, fingerprint, buffers.get(uri))
          )
          .map(uri -> _)
      }
    val rebuilt = ((held.diagnostics.keySet ++ now.keySet) -- windows.keySet).iterator.map { uri =>
      val shown = held.diagnostics.get(uri).fold(List.empty[Diagnostic])(_.all)
      val spell =
        if !now.contains(uri) then Nil
        else published.get(uri).fold(shown.filter(isSpellCheckDiagnostic))(_._1)
      val others = if shown.forall(isSpellCheckDiagnostic) then Nil else shown.filterNot(isSpellCheckDiagnostic)
      uri -> (if others.isEmpty then spell else others ++ spell, others.isEmpty)
    }.toMap
    val diagnostics = LineDiagnostics.byDocument(
      held.diagnostics,
      withoutIgnoredWords(current, rebuilt.view.mapValues(_._1).filter(_._2.nonEmpty).toMap)
    ) ++ windows.collect { case (uri, (carry, _)) if carry.diagnostics.nonEmpty => uri -> carry.diagnostics }
    val publishedEntries = published.view.mapValues(_._2).toMap ++ windows.view.mapValues(_._2)
    val cache = now.keysIterator.flatMap { uri =>
      publishedEntries.get(uri).orElse(held.spellCheckCache.get(uri)).map(uri -> _)
    }.toMap
    val bases = publishedEntries.flatMap { (uri, entry) =>
      for
        analysis <- entry.analysis
        shown    <- diagnostics.get(uri)
        if unignored && (windows.contains(uri) || rebuilt.get(uri).exists(_._2)) &&
          WindowedSpellPublish.onlyWords(entry, analysis)
      yield uri -> SpellBase(shown, analysis.content)
    }
    val moves = windows.collect {
      case (uri, (carry, _)) if carry.diagnostics ne held.diagnostics(uri) =>
        uri -> DiagnosticsMove(held.diagnostics(uri), carry.diagnostics, carry.lines, Some(carry.retouched))
    }
    current.copy(runtime =
      current.runtime.copy(languageService =
        current.runtime.languageService.copy(diagnosticsState =
          moves
            .foldLeft(held)((recorded, uriMove) => recorded.recordingMove(uriMove._1, uriMove._2))
            .copy(diagnostics = diagnostics, spellCheckCache = cache, spellBases = bases)
        )
      )
    )

  private def buffersByUri(state: AppState): Map[DocumentUri, Buffer] =
    state.persisted.buffers.values.map(buffer => diagnosticsUri(buffer) -> buffer).toMap

  /** `entry` as it reads in `buffer` now, when only its text has changed since the analysis and the edits are known. */
  private def movedToCurrent(
    entry: SpellCheckCacheEntry,
    fingerprint: SpellCheckFingerprint,
    buffer: Option[Buffer]
  ): Option[(List[Diagnostic], SpellCheckCacheEntry)] =
    sinceCheck(entry, fingerprint, buffer).map(edit =>
      DiagnosticsEditRemap.through(entry.diagnostics, edit.change, edit.before, edit.after) -> entry
    )

  /** The edit that turned the text `entry` checked into `buffer`'s, when only its text has changed since. */
  private def sinceCheck(
    entry: SpellCheckCacheEntry,
    fingerprint: SpellCheckFingerprint,
    buffer: Option[Buffer]
  ): Option[WindowedSpellPublish.Edit] =
    for
      current  <- buffer
      version  <- entry.contentVersion
      analysed <- entry.analysis
      if entry.fingerprint.sameDictionaryAndConfig(fingerprint)
      change <- current.document.changeSinceText(version, analysed.content)
    yield WindowedSpellPublish.Edit(change, analysed.content, current.document.content)

  /** The word covered by an active spell-check diagnostic at the cursor (#1531), read back from the buffer's current
    * content at the diagnostic's own range rather than reparsed from the diagnostic message. `None` when there is no
    * active buffer/cursor, or the cursor sits outside every spell-check diagnostic's range for that buffer.
    */
  def flaggedWordAtCursor(state: AppState): Option[String] =
    for
      buffer     <- state.activeBuffer
      cursor     <- state.activeCursorPosition
      misspelled <- misspellingAt(state, buffer, cursor)
    yield misspelled.word

  /** The misspelling `position` sits on or just after in `buffer`, which need not be the active one: a right-click
    * lands in whichever pane was clicked.
    */
  def misspellingAt(state: AppState, buffer: Buffer, position: CursorPosition): Option[Misspelling] =
    state.runtime.languageService.diagnosticsState.diagnostics
      .getOrElse(diagnosticsUri(buffer), Nil)
      .filter(isUnknownWord)
      .find(diagnostic => containsCursor(diagnostic.range, position))
      .flatMap(misspellingOf(buffer, _))

  private def isUnknownWord(diagnostic: Diagnostic): Boolean =
    diagnostic.source.contains(Source) && diagnostic.code.contains(UnknownWordCode)

  private def misspellingOf(buffer: Buffer, diagnostic: Diagnostic): Option[Misspelling] =
    for
      line <- buffer.document.content.getLine(diagnostic.range.start.line)
      word <- wordInRange(line, diagnostic.range)
    yield Misspelling(
      diagnostic.range.start.line,
      diagnostic.range.start.character,
      diagnostic.range.end.character,
      word
    )

  private[spellcheck] def withoutIgnored(
    buffer: Buffer,
    uri: DocumentUri,
    diagnostics: List[Diagnostic],
    ignores: SpellIgnores
  ): List[Diagnostic] =
    if ignores == SpellIgnores.empty then diagnostics
    else
      diagnostics.filterNot { diagnostic =>
        isUnknownWord(diagnostic) &&
        misspellingOf(buffer, diagnostic).exists(found =>
          ignores.hides(uri, IgnoredOccurrence(found.line, found.start, found.word))
        )
      }

  /** `state` with the writer's dismissals applied to the diagnostics already published, so a dismissal shows at once
    * instead of waiting for the next analysis.
    */
  def withIgnoresApplied(state: AppState): AppState =
    val diagnosticsState = state.runtime.languageService.diagnosticsState
    state.copy(runtime =
      state.runtime.copy(languageService =
        state.runtime.languageService.copy(diagnosticsState =
          diagnosticsState.copy(diagnostics =
            LineDiagnostics.byDocument(
              diagnosticsState.diagnostics,
              withoutIgnoredWords(state, LineDiagnostics.lists(diagnosticsState.diagnostics))
            )
          )
        )
      )
    )

  /** `diagnostics` less what the writer has dismissed since the analysis they came from started. */
  private def withoutIgnoredWords(
    current: AppState,
    diagnostics: Map[DocumentUri, List[Diagnostic]]
  ): Map[DocumentUri, List[Diagnostic]] =
    val ignores = current.runtime.languageService.diagnosticsState.spellIgnores
    if ignores == SpellIgnores.empty then diagnostics
    else
      val buffers = current.persisted.buffers.values.map(buffer => diagnosticsUri(buffer) -> buffer).toMap
      diagnostics
        .map((uri, found) => uri -> buffers.get(uri).fold(found)(withoutIgnored(_, uri, found, ignores)))
        .filter((_, found) => found.nonEmpty)

  private def containsCursor(range: LspRange, cursor: CursorPosition): Boolean =
    cursor.line == range.start.line && cursor.column >= range.start.character &&
      cursor.column <= range.end.character

  private def wordInRange(line: String, range: LspRange): Option[String] =
    val start = range.start.character.max(0).min(line.length)
    val end   = range.end.character.max(start).min(line.length)
    Option.when(end > start)(line.substring(start, end))

  def diagnosticsUri(buffer: Buffer): DocumentUri =
    diagnosticsUri(buffer.id, buffer.document.filePath)

  /** `Path.toUri` stats the file on Unix, so callers on a hot path should hold on to the result. */
  def diagnosticsUri(bufferId: BufferId, filePath: Option[Path]): DocumentUri =
    filePath.map(path => DocumentUri(path.toUri.toString)).getOrElse(bufferDiagnosticsUri(bufferId))

  def bufferDiagnosticsUri(bufferId: BufferId): DocumentUri =
    DocumentUri(s"buffer:${bufferId.value}")

  private[spellcheck] def shouldCheck(buffer: Buffer, config: AppConfig): Boolean =
    config.languageToolsConfig.spellCheck.enabled && buffer.usesTextFont &&
      config.largeFiles.allowsSpellCheck(buffer.document)

  private[spellcheck] def dictionaryLoadDiagnostics(failures: List[String]): List[Diagnostic] =
    failures.map { message =>
      Diagnostic(
        range = LspRange(LspPosition(0, 0), LspPosition(0, 0)),
        severity = Some(DiagnosticSeverity.Warning),
        message = message,
        source = Some(Source),
        code = Some("dictionary-load-failed")
      )
    }

  private def diagnosticMessage(word: String, suggestions: List[String]): String =
    val base = s"Possible spelling issue: $word"
    suggestions.distinct match
      case Nil =>
        base
      case suggestion :: Nil =>
        s"$base (suggestion: $suggestion)"
      case values =>
        s"$base (suggestions: ${values.mkString(", ")})"

  /** Whether the dictionary accepts `token`, after ICONV (#1182) normalises input character variants (ligatures,
    * alternate quote glyphs, ...) exactly as hunspell does before matching. A typographic apostrophe is the same letter
    * as a straight one whether or not the dictionary declares it, and a word joined by apostrophes is right when each
    * of its parts is ("o'clock", "colour's").
    */
  private[spellcheck] def accepts(token: String, dictionary: DictionaryContext): Boolean =
    val converted = HunspellFormat.applyConversionTable(token, dictionary.iconv)
    val straight  = converted.replace('’', '\'').replace('ʼ', '\'')
    WordAcceptance.accepts(converted, dictionary) || WordAcceptance.accepts(straight, dictionary) ||
    (straight.contains('\'') && straight.split('\'').forall(part => WordAcceptance.accepts(part, dictionary)))

  /** Whether `word` should be skipped regardless of dictionary membership (#1528):
    *   - it carries a digit at all (a numeric compound like "COVID-19" or an alphanumeric identifier like "MP3" --
    *     hunspell dictionaries have no notion of digits, so no spelling of one is ever "in the dictionary")
    *   - it is a capitalized word (not an all-caps acronym) that is not the first word of its sentence -- far more
    *     often a proper noun than a genuine misspelling, and dictionaries cannot enumerate every proper noun
    *   - it is an all-caps acronym, regardless of sentence position
    *
    * Caution, here be imagine dragons: this is a heuristic, not a certainty. A genuinely misspelled proper noun in a
    * non-sentence-initial, capitalized position is indistinguishable from a correctly-spelled one this dictionary has
    * simply never seen, so it is silently accepted (a false negative) rather than flagged -- see `SpellCheckerSpec`'s
    * "known limitation" test.
    */
  private def isExemptFromCasing(word: String, sentenceInitial: Boolean): Boolean =
    word.exists(_.isDigit) || isAllCapsAcronym(word) || isCapitalizedNotSentenceInitial(word, sentenceInitial)

  private def isAllCapsAcronym(word: String): Boolean =
    word.length >= 2 && word.exists(_.isUpper) && !word.exists(_.isLower)

  private def isCapitalizedNotSentenceInitial(word: String, sentenceInitial: Boolean): Boolean =
    !sentenceInitial && word.headOption.exists(_.isUpper) && word.exists(_.isLower)

  /** Whether the token starting at `matchStart` in `line` is the first word of its sentence: either nothing but
    * whitespace precedes it, or the nearest non-whitespace character before it is a sentence-ending mark.
    */
  private[spellcheck] def isSentenceInitial(line: String, matchStart: Int): Boolean =
    // Read back from the word rather than copying the line before it: this runs for every word checked (#3225).
    @tailrec
    def lastNonBlank(index: Int): Int =
      if index < 0 || !line.charAt(index).isWhitespace then index else lastNonBlank(index - 1)
    val preceding = lastNonBlank(matchStart - 1)
    preceding < 0 || SentenceTerminators.contains(line.charAt(preceding))

  private val SentenceTerminators = Set('.', '!', '?')

  private[spellcheck] def isSpellCheckDiagnostic(diagnostic: Diagnostic): Boolean =
    diagnostic.source.contains(Source)

  /** `diagnostics` with everything but spell-check's own dropped, and the documents left with none. */
  /** `byLine`, the diagnostics drawn on `bufferId`'s lines, less the spell-check marks on the word being typed, which
    * are held back until the caret leaves it. The very map comes back when nothing is held there.
    */
  def withoutWordInProgress(
    state: AppState,
    bufferId: BufferId,
    byLine: Map[Int, List[Diagnostic]]
  ): Map[Int, List[Diagnostic]] =
    WordInProgress.held(state).filter(_.bufferId == bufferId).fold(byLine) { word =>
      def onWord(diagnostic: Diagnostic): Boolean =
        isSpellCheckDiagnostic(diagnostic) && diagnostic.range.start.line == word.line &&
          diagnostic.range.start.character < word.end && diagnostic.range.end.character > word.start
      byLine.get(word.line).fold(byLine) { marks =>
        val shown = marks.filterNot(onWord)
        if shown.isEmpty then byLine - word.line
        else if shown eq marks then byLine
        else byLine.updated(word.line, shown)
      }
    }

  def onlySpellCheck(diagnostics: Map[DocumentUri, LineDiagnostics]): Map[DocumentUri, LineDiagnostics] =
    LineDiagnostics.byDocument(
      diagnostics,
      LineDiagnostics.lists(diagnostics).view.mapValues(_.filter(isSpellCheckDiagnostic)).filter(_._2.nonEmpty).toMap
    )

end SpellChecker
