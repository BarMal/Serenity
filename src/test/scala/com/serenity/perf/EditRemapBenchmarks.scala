package com.serenity.perf

import com.serenity.ChromeOn
import com.serenity.keystroke.events.{InsertChar, NewLine}
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange, SemanticToken, SemanticTokenData}
import com.serenity.perf.BenchmarkFixtures.{
  editorState,
  largeFindDocument,
  largeMultilineDocument,
  loremIpsumProse,
  withCursorsOnConsecutiveLines
}
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.spellcheck.{DictionaryLoader, SpellChecker}
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.*
import com.serenity.state.reducers.EditorEventReducer

/** What an edit costs when it carries many cursors or annotations (#1916), and what converting many offsets to line and
  * column costs (#1945). Needs no window: `sbt "Test/runMain com.serenity.perf.EditRemapBenchmarks"`.
  */
private[perf] object EditRemapBenchmarks:

  given Balance = Balance.default

  private val Lines       = 20_000
  private val Cursors     = 100
  private val Annotated   = 5_000
  private val FindMatches = 10_000
  private val Tokens      = 100_000
  private val Diagnosed   = 100_000

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    List(
      multiCursorTyping(),
      typingWithAnnotations(),
      semanticTokensThroughEnter(),
      semanticTokensKeyPath(),
      findWithManyMatches(),
      offsetConversions(),
      diagnosticsThroughEnter(),
      diagnosticsPublishDamage()
    ) ++ spellCheckLaneAfterKey() ++ spellCheckPublishAfterKey()

  def main(args: Array[String]): Unit =
    BenchmarkMain.run:
      BenchmarkRunner.printResults(BenchmarkRunner.runMatching(args.toList, benchmarks()))

  private def document: AppState = editorState(largeMultilineDocument(Lines), None)

  private def typed(state: AppState): AppState = EditorEventReducer.reduce(InsertChar('x'), PaneId(0), state).state

  private def buffer(state: AppState): Buffer = state.persisted.buffers(BufferId(1))

  /** Carrying a whole book's misspellings (#1924) through an Enter near its top, as a commit does: every diagnostic
    * below the new line moves down one.
    */
  private def diagnosticsThroughEnter(): BenchmarkRunner.Benchmark =
    val base = withCursorsOnConsecutiveLines(
      editorState(largeMultilineDocument(Diagnosed), None),
      count = 1,
      fromLine = 5,
      column = 4
    )
    val uri = base.runtime.bufferIndexMemos.uriFor(buffer(base))
    val flagged = LineDiagnostics.of(
      (0 until Diagnosed).toList.map(line =>
        Diagnostic(
          LspRange(LspPosition(line, 0), LspPosition(line, 4)),
          Some(DiagnosticSeverity.Warning),
          "w",
          Some("spell-check")
        )
      )
    )
    val state = base.copy(runtime =
      base.runtime.copy(languageService =
        base.runtime.languageService.copy(diagnosticsState =
          base.runtime.languageService.diagnosticsState.copy(diagnostics = Map(uri -> flagged))
        )
      )
    )
    val entered = EditorEventReducer.reduce(NewLine, PaneId(0), state).state
    def carried = DiagnosticsEditRemap.carried(state, entered)
    BenchmarkRunner.Benchmark(
      "edit_remap.diagnostics_enter_100k",
      3,
      BenchmarkIterationCounts.Reducer,
      () =>
        val moved = carried.runtime.languageService.diagnosticsState.diagnostics.getOrElse(uri, LineDiagnostics.empty)
        assert(moved.length == Diagnosed, s"carried ${moved.length} of $Diagnosed diagnostics")
        assert(moved.onLine(Diagnosed).nonEmpty, "the last line's diagnostic did not move down with its line")
      ,
      () => carried
    )

  /** The damage of a publish that marks the first word of each of 5,000 lines: no edit carried them, so every mark
    * that came is damaged on its own cells.
    */
  private def diagnosticsPublishDamage(): BenchmarkRunner.Benchmark =
    val state = editorState(largeMultilineDocument(Annotated), None)
    val uri   = state.runtime.bufferIndexMemos.uriFor(buffer(state))
    val marks = (0 until Annotated).toList.map(line =>
      Diagnostic(
        LspRange(LspPosition(line, 0), LspPosition(line, 4)),
        Some(DiagnosticSeverity.Information),
        "Possible spelling issue",
        source = Some(SpellChecker.Source),
        code = Some(SpellChecker.UnknownWordCode)
      )
    )
    val held = state.runtime.languageService.diagnosticsState
    val published = state.copy(runtime =
      state.runtime.copy(languageService =
        state.runtime.languageService.copy(diagnosticsState = held.published(uri, marks))
      )
    )
    def damage = DamageProducer.forTransition(state, published)
    BenchmarkRunner.Benchmark(
      "edit_remap.diagnostics_publish_damage_5k",
      3,
      BenchmarkIterationCounts.Reducer,
      () =>
        assert(
          Damage.damagesLine(buffer(state).id, damage, Annotated - 1),
          "the last marked line was not damaged"
        )
      ,
      () => damage
    )

  private def multiCursorTyping(): BenchmarkRunner.Benchmark =
    val state = withCursorsOnConsecutiveLines(document, count = Cursors, fromLine = 5_000, column = 4)
    BenchmarkRunner.Benchmark(
      "edit_remap.multi_cursor_100",
      3,
      BenchmarkIterationCounts.Reducer,
      () => assert(buffer(typed(state)).editing.cursors.size == Cursors),
      () => typed(state)
    )

  private def typingWithAnnotations(): BenchmarkRunner.Benchmark =
    val base      = withCursorsOnConsecutiveLines(document, count = 1, fromLine = 10_000, column = 4)
    val positions = (0 until Annotated).toList.map(index => CursorPosition(index * 4 % Lines, index % 20))
    val state = base.copy(persisted =
      base.persisted.copy(buffers =
        base.persisted.buffers.updated(
          BufferId(1),
          buffer(base).copy(annotations =
            buffer(base).annotations.copy(
              bookmarks = positions,
              placeholders = positions.map(Placeholder(_, "to write")),
              documentComments = positions.map(position => DocumentComment(position, position.moveRight, "note"))
            )
          )
        )
      )
    )
    BenchmarkRunner.Benchmark(
      "edit_remap.typing_5k_annotations",
      3,
      BenchmarkIterationCounts.Reducer,
      () => assert(buffer(typed(state)).annotations.placeholders.size == Annotated),
      () => typed(state)
    )

  /** The spell-check lane's work after one key in 300 paragraphs of spell-checked prose: the whole refresh it ran
    * before, whose diagnostics the publish never read, and the analysis alone it runs now.
    */
  private def spellCheckLaneAfterKey(): List[BenchmarkRunner.Benchmark] =
    val config   = ChromeOn.config
    val snapshot = DictionaryLoader.loadSnapshot(config.languageToolsConfig.spellCheck, WarmDictionary.cacheFor(config))
    val base     = editorState(loremIpsumProse(300), None)
    val warmed = SpellChecker.refreshDiagnostics(
      base.copy(persisted = base.persisted.copy(config = config)),
      snapshot
    )
    val held    = buffer(warmed)
    val content = held.document.content
    val at      = content.lineColumnToOffset(150, 40)
    val keyed = warmed.copy(persisted =
      warmed.persisted.copy(buffers =
        warmed.persisted.buffers.updated(
          BufferId(1),
          held.copy(document =
            held.document.edited(
              Rope(content.sliceString(0, at) + "x" + content.sliceString(at, content.weight)),
              ChangeSet.single(content.weight, at, at, "x")
            )
          )
        )
      )
    )
    def marks(state: AppState): Int = state.runtime.languageService.diagnosticsState.diagnostics.values.map(_.size).sum
    List(
      BenchmarkRunner.Benchmark(
        "spellcheck.lane_refresh_after_key_prose",
        3,
        20,
        () => assert(marks(SpellChecker.refreshDiagnostics(keyed, snapshot)) > 10_000),
        () => SpellChecker.refreshDiagnostics(keyed, snapshot)
      ),
      BenchmarkRunner.Benchmark(
        "spellcheck.lane_entries_after_key_prose",
        3,
        20,
        () => assert(SpellChecker.analyzedEntries(keyed, snapshot).values.map(_.diagnostics.size).sum > 10_000),
        () => SpellChecker.analyzedEntries(keyed, snapshot)
      )
    )

  /** Publishing the check of one key in 300 paragraphs of spell-checked prose, and the lines the next frame repaints
    * for it: replacing the lines the check read again, and rebuilding the document's diagnostics whole, as a publish
    * does when what is shown no longer descends from the last one.
    */
  private def spellCheckPublishAfterKey(): List[BenchmarkRunner.Benchmark] =
    val config   = ChromeOn.config
    val snapshot = DictionaryLoader.loadSnapshot(config.languageToolsConfig.spellCheck, WarmDictionary.cacheFor(config))
    val base     = editorState(loremIpsumProse(300), None)
    val warmed = SpellChecker.refreshDiagnostics(base.copy(persisted = base.persisted.copy(config = config)), snapshot)
    val printed = SpellChecker.applyIfCurrent(
      warmed,
      SpellChecker.analyzedEntries(warmed, snapshot),
      SpellChecker.analysisFingerprints(warmed, snapshot.fingerprints),
      snapshot.fingerprints
    )
    val held    = buffer(printed)
    val content = held.document.content
    val at      = content.lineColumnToOffset(150, 40)
    val keyed = DiagnosticsEditRemap.carried(
      printed,
      printed.copy(persisted =
        printed.persisted.copy(buffers =
          printed.persisted.buffers.updated(
            BufferId(1),
            held.copy(document =
              held.document.edited(
                Rope(content.sliceString(0, at) + "x" + content.sliceString(at, content.weight)),
                ChangeSet.single(content.weight, at, at, "x")
              )
            )
          )
        )
      )
    )
    val unbased = keyed.copy(runtime =
      keyed.runtime.copy(languageService =
        keyed.runtime.languageService
          .copy(diagnosticsState = keyed.runtime.languageService.diagnosticsState.copy(spellBases = Map.empty))
      )
    )
    val checked  = SpellChecker.analyzedEntries(keyed, snapshot)
    val expected = SpellChecker.analysisFingerprints(keyed, snapshot.fingerprints)
    def repainted(from: AppState): Int =
      val before    = from.runtime.languageService.diagnosticsState
      val published = SpellChecker.applyIfCurrent(from, checked, expected, snapshot.fingerprints)
      val after     = published.runtime.languageService.diagnosticsState
      after.diagnostics.iterator.map { (uri, now) =>
        AnnotationLineIndex
          .changedLines(before.diagnostics.getOrElse(uri, LineDiagnostics.empty), now, after.lastMoves.get(uri))
          .size
      }.sum
    List(
      BenchmarkRunner.Benchmark(
        "spellcheck.publish_after_key_prose_windowed",
        3,
        20,
        () => assert(repainted(keyed) <= 3),
        () => repainted(keyed)
      ),
      BenchmarkRunner.Benchmark(
        "spellcheck.publish_after_key_prose_whole",
        3,
        20,
        () => assert(repainted(unbased) <= 3),
        () => repainted(unbased)
      )
    )

  /** The commit of an Enter in a document holding [[Tokens]] semantic tokens, five to a line, moving every one below
    * it.
    */
  private def semanticTokensThroughEnter(): BenchmarkRunner.Benchmark =
    val base   = withCursorsOnConsecutiveLines(document, count = 1, fromLine = 10_000, column = 4)
    val uri    = base.runtime.bufferIndexMemos.uriFor(buffer(base))
    val tokens = List.tabulate(Tokens)(index => SemanticToken(index / 5, index % 5 * 4, 3, "variable", Set.empty))
    val held   = base.runtime.languageService.semanticTokensState
    val state = base.copy(runtime =
      base.runtime.copy(languageService =
        base.runtime.languageService
          .copy(semanticTokensState = held.copy(byUri = held.byUri.updated(uri, SemanticTokenData.from(tokens))))
      )
    )
    val entered = EditorEventReducer.reduce(NewLine, PaneId(0), state).state
    def carried = SemanticTokensEditRemap.carried(state, entered)
    BenchmarkRunner.Benchmark(
      "edit_remap.semantic_tokens_enter_100k",
      3,
      BenchmarkIterationCounts.Reducer,
      () =>
        assert(
          carried.runtime.languageService.semanticTokensState.byUri
            .get(uri)
            .exists(moved => moved.size == Tokens && moved.tokens.lastOption.exists(_.line == Tokens / 5))
        ),
      () => carried
    )

  /** The token work a keystroke's commit does before its frame in a document holding 10,000 semantic tokens, five to a
    * line: carrying them through the edit and refreshing the buffer's index of them, as `prepareCommit` runs both.
    */
  private def semanticTokensKeyPath(): BenchmarkRunner.Benchmark =
    val base   = withCursorsOnConsecutiveLines(document, count = 1, fromLine = 1_000, column = 4)
    val uri    = base.runtime.bufferIndexMemos.uriFor(buffer(base))
    val tokens = List.tabulate(10_000)(index => SemanticToken(index / 5, index % 5 * 4, 3, "variable", Set.empty))
    val held   = base.runtime.languageService.semanticTokensState
    val state = base
      .copy(runtime =
        base.runtime.copy(languageService =
          base.runtime.languageService
            .copy(semanticTokensState = held.copy(byUri = held.byUri.updated(uri, SemanticTokenData.from(tokens))))
        )
      )
      .withBufferIndexesRefreshed
    val keyed     = typed(state)
    def committed = SemanticTokensEditRemap.carried(state, keyed).withBufferIndexesRefreshed
    BenchmarkRunner.Benchmark(
      "edit_remap.semantic_tokens_key_10k",
      3,
      BenchmarkIterationCounts.Reducer,
      () => assert(committed.semanticTokensAvailability(BufferId(1)).exists(_ != SemanticTokensAvailability.Pending)),
      () => committed
    )

  private def findWithManyMatches(): BenchmarkRunner.Benchmark =
    val content = Rope(largeFindDocument(matches = 12_000))
    BenchmarkRunner.Benchmark(
      "edit_remap.find_10k_matches",
      3,
      20,
      () =>
        assert(FindSearch.search(content, "needle", FindOptions.default, 0, FindMatches).results.size == FindMatches),
      () => FindSearch.search(content, "needle", FindOptions.default, 0, FindMatches)
    )

  private def offsetConversions(): BenchmarkRunner.Benchmark =
    val content = Rope(largeMultilineDocument(Lines))
    val offsets = (0 until 10_000).map(index => index * (content.weight / 10_000))
    BenchmarkRunner.Benchmark(
      "edit_remap.offsets_to_line_column_10k",
      3,
      20,
      () => assert(offsets.map(content.offsetToLineColumn).last._1 > 0),
      () => offsets.map(content.offsetToLineColumn)
    )

end EditRemapBenchmarks
