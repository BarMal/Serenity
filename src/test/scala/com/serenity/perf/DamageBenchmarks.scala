package com.serenity.perf

import com.serenity.ChromeOn
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{RenderDamageGranularity, StatusLinePlacement}
import com.serenity.keystroke.events.{InsertChar, MoveDown, MoveRight, ScrollDown}
import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.perf.BenchmarkFixtures.{
  deepViewport,
  editorState,
  largeMarkdownDocument,
  largeMultilineDocument,
  loremIpsumProse,
  withCursorsOnConsecutiveLines
}
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.spellcheck.{DictionaryLoader, SpellChecker}
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, BufferId, Damage, DiagnosticsEditRemap, PaneId}
import com.serenity.state.reducers.EditorEventReducer
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.{MockRenderSurface, VerticalNavSupport}

/** #997's Rows-vs-Cells damage-computation comparison, across the five scenarios the issue names. This measures the
  * cost of computing and representing a `Damage` value under each `renderDamageGranularity` setting -- not paint cost,
  * since the `Cells` paint path that would consume the extra precision belongs to #999, not here. Kept apart from
  * [[PerformanceBenchmarks]] for the same reason [[BenchmarkFixtures]] is: a fixture edit and a measurement edit stay
  * separate.
  */
private[perf] object DamageBenchmarks:

  given Balance = Balance.default

  /** One before/after `AppState` pair per scenario. */
  final private case class DamageScenarios(
      longLine: (AppState, AppState),
      shortLine: (AppState, AppState),
      multiCursor: (AppState, AppState),
      markdown: (AppState, AppState),
      markdownEdit: (Int, Int),
      scroll: (AppState, AppState),
      largeDocumentCaretMove: (AppState, AppState)
  )

  private def scenarios(): DamageScenarios =
    def editedContentPair(text: String, insertAt: Int, insertion: String): (AppState, AppState) =
      val before = editorState(text, Some(LanguageId.Scala))
      val buffer = before.persisted.buffers(BufferId(1))
      val after =
        before.copy(persisted =
          before.persisted.copy(buffers =
            before.persisted.buffers.updated(
              BufferId(1),
              buffer.copy(document =
                buffer.document.copy(content =
                  // `insertAt` is a fixed, known-in-range benchmark offset, so this is expected to always succeed.
                  buffer.document.content
                    .insert(insertAt, insertion)
                    .getOrElse(throw new NoSuchElementException(s"expected insert at $insertAt to succeed"))
                )
              )
            )
          )
        )
      (before, after)

    val multiCursorBefore = withCursorsOnConsecutiveLines(
      editorState(largeMultilineDocument(lines = 2_000), Some(LanguageId.Scala)),
      count = 50,
      fromLine = 500,
      column = 4
    )
    val multiCursorAfter = EditorEventReducer.reduce(InsertChar('x'), PaneId(0), multiCursorBefore).state

    val markdownDoc = largeMarkdownDocument(sections = 200).mkString("\n")
    val markdownAt  = markdownDoc.length / 2
    val (markdownBefore, markdownAfter) =
      editedContentPair(markdownDoc, insertAt = markdownAt, insertion = "y")
    def asMarkdown(state: AppState): AppState =
      state.copy(persisted =
        state.persisted.copy(buffers =
          state.persisted.buffers.view
            .mapValues(buffer => buffer.copy(document = buffer.document.copy(language = Some(LanguageId.Markdown))))
            .toMap
        )
      )

    val scrollBase = editorState(largeMultilineDocument(lines = 20_000), Some(LanguageId.Scala))
    val scrollDeep = scrollBase.copy(persisted =
      scrollBase.persisted.copy(buffers =
        scrollBase.persisted.buffers.view.mapValues(_.copy(viewport = deepViewport)).toMap
      )
    )
    val scrollAfter = EditorEventReducer.reduce(ScrollDown(1), PaneId(0), scrollDeep).state

    val largeDocument = editorState(largeMultilineDocument(lines = 100_000), Some(LanguageId.Scala))
    val movedDown     = VerticalNavSupport.dispatch(MoveDown, PaneId(0), largeDocument).state

    DamageScenarios(
      longLine = editedContentPair("x" * 4_000, insertAt = 2_000, insertion = "y"),
      shortLine = editedContentPair("hi", insertAt = 1, insertion = "y"),
      multiCursor = (multiCursorBefore, multiCursorAfter),
      markdown = (asMarkdown(markdownBefore), asMarkdown(markdownAfter)),
      markdownEdit = markdownBefore.persisted.buffers(BufferId(1)).document.content.offsetToLineColumn(markdownAt),
      scroll = (scrollDeep, scrollAfter),
      largeDocumentCaretMove = (largeDocument, movedDown)
    )

  private def markdownCell(at: (Int, Int)): Damage = Damage.BufferCells(BufferId(1), at._1, at._2, Some(at._2 + 1))

  private def pair(
    name: String,
    beforeState: => AppState,
    afterState: => AppState,
    verifyRows: Damage => Unit,
    verifyCells: Damage => Unit
  ): List[BenchmarkRunner.Benchmark] =
    def withGranularity(state: AppState, granularity: RenderDamageGranularity): AppState =
      state.copy(persisted =
        state.persisted.copy(config = state.persisted.config.withRenderDamageGranularity(granularity))
      )
    lazy val rowsBefore  = withGranularity(beforeState, RenderDamageGranularity.Rows)
    lazy val rowsAfter   = withGranularity(afterState, RenderDamageGranularity.Rows)
    lazy val cellsBefore = withGranularity(beforeState, RenderDamageGranularity.Cells)
    lazy val cellsAfter  = withGranularity(afterState, RenderDamageGranularity.Cells)
    BenchmarkRunner.Benchmark.sharing((rowsBefore, rowsAfter, cellsBefore, cellsAfter))(
      List(
        BenchmarkRunner.Benchmark(
          s"damage.$name.rows",
          3,
          BenchmarkIterationCounts.Damage,
          () => verifyRows(DamageProducer.forTransition(rowsBefore, rowsAfter)),
          () => DamageProducer.forTransition(rowsBefore, rowsAfter)
        ),
        BenchmarkRunner.Benchmark(
          s"damage.$name.cells",
          3,
          BenchmarkIterationCounts.Damage,
          () => verifyCells(DamageProducer.forTransition(cellsBefore, cellsAfter)),
          () => DamageProducer.forTransition(cellsBefore, cellsAfter)
        )
      )
    )

  /** #1891: the screen area a caret move publishes, with no status row and with the pinned one that shows the caret's
    * position. `None` from the renderer means the whole canvas; anything else must be strictly smaller. The verify step
    * prints the share of the canvas the published rects cover.
    */
  private def caretMoveRepaint(name: String, placement: StatusLinePlacement): BenchmarkRunner.Benchmark =
    val font = TestFontSpecs.logical("Monospaced", 12f)
    // The canvas a mock surface clears is this many pixels: the cell AWT's metrics gave 12 pt Monospaced (7 x 15, ascent
    // 12, the same with the machine's fonts and CI's), kept as a constant so the benchmark's workload stays what it was.
    val metrics      = CellMetrics(charWidth = 7, lineHeight = 15, ascent = 12)
    val viewport     = BenchmarkFixtures.viewportSize
    lazy val fixture = editorState(largeMultilineDocument(lines = 200), Some(LanguageId.Scala))
    lazy val before =
      fixture.copy(persisted =
        fixture.persisted.copy(config = fixture.persisted.config.withStatusLinePlacement(placement))
      )
    lazy val after  = EditorEventReducer.reduce(MoveRight, PaneId(0), before).state
    lazy val damage = DamageProducer.forTransition(before, after)
    def repaintAfterCaretMove(): Option[List[PixelRect]] =
      val surface = MockRenderSurface(viewport.width, viewport.height, persistentContent = true)
      val caches  = TestMeasure.renderCaches()
      def frame(state: AppState, frameDamage: Damage) =
        RendererEntryPoints.renderWithRepaintRects(
          state,
          cursorVisible = false,
          surface,
          viewport,
          font,
          font,
          font,
          metrics,
          metrics,
          None,
          frameDamage,
          caches
        )
      val _ = frame(before, Damage.Everything)
      frame(after, damage)
    val canvasAreaPx = viewport.width * metrics.charWidth * viewport.height * metrics.lineHeight
    def verifySmallerThanCanvas(): Unit =
      val region = repaintAfterCaretMove()
      val areaPx = region.map(_.map(rect => rect.widthPx * rect.heightPx).sum)
      assert(areaPx.exists(_ < canvasAreaPx), s"repaint region $region")
      areaPx.foreach { area =>
        println(f"$name: ${100.0 * area / canvasAreaPx}%.1f%% of the canvas in ${region.fold(0)(_.size)} rects")
      }
    BenchmarkRunner.Benchmark.building((fixture, before, after, damage))(
      BenchmarkRunner.Benchmark(
        name,
        3,
        BenchmarkIterationCounts.Damage,
        () => verifySmallerThanCanvas(),
        () => repaintAfterCaretMove()
      )
    )

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    lazy val s = scenarios()

    pair(
      "single_char_long_line",
      s.longLine._1,
      s.longLine._2,
      verifyRows = damage => assert(damage == Damage.BufferRows(BufferId(1), Set(0))),
      verifyCells = damage => assert(damage == Damage.BufferCells(BufferId(1), 0, 2_000, Some(2_001)))
    ) ++ pair(
      "single_char_short_line",
      s.shortLine._1,
      s.shortLine._2,
      verifyRows = damage => assert(damage == Damage.BufferRows(BufferId(1), Set(0))),
      verifyCells = damage => assert(damage == Damage.BufferCells(BufferId(1), 0, 1, Some(2)))
    ) ++ pair(
      "multi_cursor",
      s.multiCursor._1,
      s.multiCursor._2,
      // 50 single-character inserts on consecutive rows merge into one offset range spanning every row between them --
      // Cells degrades to BufferRows here because the merged range is not confined to a single row, exactly the
      // multi-row fallback #997 calls out.
      verifyRows = damage => assert(Damage.coarsenToRows(BufferId(1), damage).size >= 50),
      verifyCells = damage => assert(Damage.coarsenToRows(BufferId(1), damage).size >= 50)
    ) ++ pair(
      "markdown",
      s.markdown._1,
      s.markdown._2,
      // MarkdownSource uses the text font (measured layout), whose edits name the cells they changed under either
      // setting: a frame reads cells as the rows they fall on, so a proportional edit is redrawn whole on its row.
      verifyRows = damage => assert(damage == markdownCell(s.markdownEdit), s"markdown edit damaged $damage"),
      verifyCells = damage => assert(damage == markdownCell(s.markdownEdit), s"markdown edit damaged $damage")
    ) ++ pair(
      "scroll",
      s.scroll._1,
      s.scroll._2,
      // A scroll changes no buffer *content*, but it does move `viewport.topLine`, which `viewportDamage` keys off.
      // Both settings are equivalent here, exactly as #997 predicts: one scroll fact, whose size does not grow with
      // the buffer's 20,000 lines (#1891). The status row shows no viewport, so no `Chrome`.
      verifyRows = damage => assert(damage == Damage.BufferScrolled(BufferId(1))),
      verifyCells = damage => assert(damage == Damage.BufferScrolled(BufferId(1)))
    ) ++ pair(
      "caret_move_100k_lines",
      s.largeDocumentCaretMove._1,
      s.largeDocumentCaretMove._2,
      // Whatever the move does to the viewport, no fact may list the 100k lines one by one (#1891).
      verifyRows = damage => assert(Damage.coarsenToRows(BufferId(1), damage).size <= 2, damage.toString.take(200)),
      verifyCells = damage => assert(Damage.coarsenToRows(BufferId(1), damage).size <= 2, damage.toString.take(200))
    ) :+ caretMoveRepaint("damage.caret_move.repaint_region", StatusLinePlacement.Off) :+
      caretMoveRepaint("damage.caret_move.repaint_region.pinned_status", StatusLinePlacement.Pinned) :+
      diagnosticsPublish() :+
      editAndPublishFrame()

  /** The damage of a frame that spans a key typed near the top of 300 paragraphs of spell-checked prose and the
    * windowed publish of its check: the two moves of the marks, with thousands of them below the caret.
    */
  private def editAndPublishFrame(): BenchmarkRunner.Benchmark =
    lazy val frame =
      val config = ChromeOn.config
      val snapshot =
        DictionaryLoader.loadSnapshot(config.languageToolsConfig.spellCheck, WarmDictionary.cacheFor(config))
      def published(state: AppState): AppState =
        SpellChecker.applyIfCurrent(
          state,
          SpellChecker.analyzedEntries(state, snapshot),
          SpellChecker.analysisFingerprints(state, snapshot.fingerprints),
          snapshot.fingerprints
        )
      val base    = editorState(loremIpsumProse(300), None)
      val first   = published(base.copy(persisted = base.persisted.copy(config = config)))
      val held    = first.persisted.buffers(BufferId(1))
      val content = held.document.content
      val at      = content.lineColumnToOffset(10, 4)
      val keyed = DiagnosticsEditRemap.carried(
        first,
        first.copy(persisted =
          first.persisted.copy(buffers =
            first.persisted.buffers.updated(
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
      first -> published(keyed)
    def damage = DamageProducer.forTransition(frame._1, frame._2)
    BenchmarkRunner.Benchmark(
      "damage.edit_and_publish_frame",
      3,
      BenchmarkIterationCounts.Damage,
      () => assert(Damage.damagesLine(BufferId(1), damage, 10), s"the typed line was not damaged: $damage"),
      () => damage
    )

  /** The damage of a publish that marks the first word of each of 5,000 lines: no edit carried them, so the marks that
    * came are what is drawn differently.
    */
  private def diagnosticsPublish(): BenchmarkRunner.Benchmark =
    val marked     = 5_000
    lazy val state = editorState(largeMultilineDocument(marked), None)
    lazy val published =
      val buffer = state.persisted.buffers(BufferId(1))
      val uri    = state.runtime.bufferIndexMemos.uriFor(buffer)
      val marks = (0 until marked).toList.map(line =>
        Diagnostic(
          LspRange(LspPosition(line, 0), LspPosition(line, 4)),
          Some(DiagnosticSeverity.Information),
          "Possible spelling issue",
          source = Some(SpellChecker.Source),
          code = Some(SpellChecker.UnknownWordCode)
        )
      )
      val held = state.runtime.languageService.diagnosticsState
      state.copy(runtime =
        state.runtime.copy(languageService =
          state.runtime.languageService.copy(diagnosticsState = held.published(uri, marks))
        )
      )
    def damage = DamageProducer.forTransition(state, published)
    BenchmarkRunner.Benchmark(
      "damage.diagnostics_publish_5k",
      3,
      BenchmarkIterationCounts.Damage,
      () => assert(Damage.damagesLine(BufferId(1), damage, marked - 1), "the last marked line was not damaged"),
      () => damage
    )

end DamageBenchmarks
