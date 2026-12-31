package com.serenity.perf

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import scala.concurrent.duration.*

import cats.effect.unsafe.IORuntime
import cats.effect.{Deferred, IO, Resource}
import com.serenity.app.NextPageText
import com.serenity.config.AppConfig
import com.serenity.document.DocumentOutline
import com.serenity.keystroke.events.{
  Event,
  ModalInsertChar,
  ModalSubmit,
  OpenFind,
  OpenGotoLine,
  PageDown,
  PageUp,
  RunCommand,
  ScrollDown
}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.spellcheck.{DictionaryLoader, SpellChecker}
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.manager.{DamageProducer, FindViewport, RenderCaches, ScenePrefetch, StateManager, WrapAhead}
import com.serenity.state.models.{
  AppState,
  Buffer,
  BufferId,
  Damage,
  FindOptions,
  FindSearch,
  FindSearchPurpose,
  FindSearchRequest,
  ModalType,
  PaneId
}
import com.serenity.state.reducers.{EditorEventReducer, ModalEventReducer}
import com.serenity.testkit.{StateManagerOwner, VariedVocabulary}
import com.serenity.text.TextStatistics
import com.serenity.ui.layout.WrappedLineCache
import com.serenity.{FramePixels, setBufferForPane}

/** A writer's session on a novel-length manuscript ([[NovelManuscript]], #3225): opening it, typing mid-chapter,
  * paging, jumping to a far chapter or the next heading, and the outline and word count a refresh reads after an edit.
  * Spell check is on, as it is in the editor by default.
  */
private[perf] object NovelBenchmarks:

  given Balance = Balance.default

  private val TypingChapter = 15
  private val NearChapter   = 2
  private val FarChapter    = 28

  /** Edited copies the outline row reads in turn; each read is the first since its edit. */
  private val OutlineEdits = 64

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    val openings = Openings()
    openFirstFrame(openings) :: openSquigglesVisible(openings) :: openSquigglesSettled(
      openings
    ) :: openSquigglesSettledVaried(openings) :: LaptopFrameBenchmarks.typingBenchmark(
      "novel.typing.mid_chapter",
      session(NovelManuscript.midChapterLine(TypingChapter))
    ) :: EreaderTypingBenchmarks.typingBenchmark(
      "novel.typing_frame_2x.mid_chapter_page.skia_raster",
      session(NovelManuscript.midChapterLine(TypingChapter))._1
    ) :: navigation() ::: firstPageDownCold() :: outlineAfterEdit() :: firstWheelStep() :: jumpToUnseenChapter() ::
      heldPageDownFrame() :: firstWheelStepAsDrawn() :: jumpAfterAPause() :: findAsYouType()

  private def session(
    caretLine: Int,
    wrapAhead: WrappedLineCache => WrapAhead = _ => WrapAhead.none,
    scenePrefetch: RenderCaches => WrapAhead = _ => WrapAhead.none
  )(using IORuntime, StateManagerOwner): (StateManager, BufferId) =
    LaptopFrameBenchmarks.stateManagerHolding(
      NovelManuscript.markdown,
      cursorLine = caretLine,
      cursorColumn = 40,
      wrapAhead = wrapAhead,
      scenePrefetch = scenePrefetch,
      language = Some(LanguageId.Markdown)
    )

  /** A session showing an empty buffer, into which the manuscript is opened. */
  final private class Opening(val stateManager: StateManager, val frames: LaptopFrameBenchmarks.PersistingFrames)(using
      IORuntime
  ):

    /** The manuscript opened into the pane and its first frame drawn and presented, as the app reports it: what the
      * writer sees first.
      */
    def firstFrame(text: String = NovelManuscript.markdown): (AppState, BufferId, FramePixels) =
      val (opened, id) = (for
        id    <- stateManager.createBuffer(text, None)
        _     <- stateManager.updateState(BenchmarkFixtures.inLanguage(id, Some(LanguageId.Markdown)))
        state <- stateManager.getCurrentState
        paneId = state.persisted.layout.activeEditorPaneId.getOrElse(PaneId(0))
        _      <- stateManager.setBufferForPane(paneId, id)
        opened <- stateManager.getModel
      yield opened -> id).unsafeRunSync()
      val pixels = frames.render(opened.app, Damage.Everything)
      stateManager.runtimeLifecycle.framePresented(opened.commits).unsafeRunSync()
      (opened.app, id, pixels)

    /** The first frame, and then the first state to mark any of the manuscript's misspellings. */
    def firstMarks(): (BufferId, AppState) =
      val marked = Deferred.unsafe[IO, AppState]
      stateManager.runtimeLifecycle
        .observeCommits((_, now) => IO.whenA(spellMarked(now))(marked.complete(now).void))
        .unsafeRunSync()
      val (_, id, _) = firstFrame()
      id -> marked.get.unsafeRunSync()

    /** Every analysis the opening started, the spell pass among them, run to the end. */
    def settle(): Unit = stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()

    /** The state once [[settle]] returns. */
    def settled(): AppState =
      settle()
      stateManager.getCurrentState.unsafeRunSync()

  /** Fresh openings, each owned by the call it is built for. An opening settles its analyses as its owner releases it,
    * before its state manager goes, so no timed opening shares the machine with an earlier one's spell pass.
    */
  final private class Openings(using IORuntime):

    def next()(using owner: StateManagerOwner): Opening =
      val (stateManager, _) = LaptopFrameBenchmarks.stateManagerHolding("")
      val fresh = Opening(stateManager, LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches))
      owner.own(Resource.make(IO.unit)(_ => IO.blocking(fresh.settle())))
      fresh

  private def assertShowsChapterOne(state: AppState, id: BufferId, pixels: FramePixels): Unit =
    val shown     = state.persisted.buffers.get(id)
    val firstLine = shown.flatMap(_.document.content.getLine(0))
    assert(
      state.persisted.layout.editorPanes.values.exists(_.bufferId.contains(id)),
      "the manuscript is not in the pane"
    )
    assert(
      shown.exists(_.viewport.topLine == 0) && firstLine.contains(NovelManuscript.chapterHeading(1)),
      s"the first frame does not show chapter 1's heading: top line ${shown.map(_.viewport.topLine)}, $firstLine"
    )
    assert(LaptopFrameBenchmarks.hasPixels(pixels), "the first frame drew nothing")

  /** The first frame alone: the analyses the opening starts run on after it. */
  private def openFirstFrame(openings: Openings)(using IORuntime): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh("novel.open.first_frame", 2, 8)(openings.next())(
      verify = fresh =>
        val (state, id, pixels) = fresh.firstFrame()
        assertShowsChapterOne(state, id, pixels)
      ,
      run = _.firstFrame()
    )

  private def spellMarked(state: AppState): Boolean =
    state.runtime.languageService.diagnosticsState.diagnostics.values.exists(_.nonEmpty)

  /** Opening through to the first squiggles: the first frame and then the check of the lines it shows, which is
    * published ahead of the rest of the manuscript.
    */
  private def openSquigglesVisible(openings: Openings)(using IORuntime): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh("novel.open.squiggles_visible", 2, 8)(openings.next())(
      verify = fresh =>
        val (id, marked) = fresh.firstMarks()
        val buffer       = marked.persisted.buffers.get(id)
        val uri          = buffer.map(SpellChecker.diagnosticsUri)
        val held         = marked.runtime.languageService.diagnosticsState
        val lines        = uri.flatMap(held.diagnostics.get).fold(List.empty[Int])(_.all.map(_.range.start.line))
        val screen       = buffer.fold(0)(_.viewport.visibleLines)
        assert(lines.nonEmpty, "nothing on the first screens was marked")
        assert(uri.exists(!held.spellCheckCache.contains(_)), "the first marks waited for the whole manuscript")
        assert(lines.forall(_ <= 3 * screen), s"marks beyond the screens checked first: ${lines.maxOption}")
      ,
      run = _.firstMarks()
    )

  /** Opening through to the squiggles: the first frame and then the spell pass the writer waits on for them. */
  private def openSquigglesSettled(openings: Openings)(using IORuntime): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh("novel.open.squiggles_settled", 2, 8)(openings.next())(
      verify = fresh =>
        val (state, id, pixels) = fresh.firstFrame()
        assertShowsChapterOne(state, id, pixels)
        val settled = fresh.settled()
        val marks = settled.persisted.buffers
          .get(id)
          .flatMap(buffer =>
            settled.runtime.languageService.diagnosticsState.diagnostics.get(SpellChecker.diagnosticsUri(buffer))
          )
          .fold(0)(_.length)
        assert(marks > 0, "the spell pass marked none of the manuscript's misspellings")
      ,
      run = fresh =>
        val _ = fresh.firstFrame()
        fresh.settled()
    )

  /** A novel-length manuscript whose vocabulary is as varied as a real one's: the novel's repeats a few hundred words,
    * which flatters a spell pass that leans on repetition (#3225 item 6).
    */
  private lazy val variedManuscript: String =
    val config = AppConfig.default
    val snapshot =
      DictionaryLoader.loadSnapshot(config.languageToolsConfig.spellCheck, WarmDictionary.cacheFor(config))
    VariedVocabulary.prose(snapshot.context, paragraphs = 1_400, seed = 7L)

  /** [[openSquigglesSettled]] for [[variedManuscript]]. */
  private def openSquigglesSettledVaried(openings: Openings)(using IORuntime): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh("novel.open.squiggles_settled.varied_vocabulary", 2, 8) {
      val _ = variedManuscript
      openings.next()
    }(
      verify = fresh =>
        val (_, id, pixels) = fresh.firstFrame(variedManuscript)
        assert(LaptopFrameBenchmarks.hasPixels(pixels), "the first frame drew nothing")
        val settled = fresh.settled()
        val marks = settled.persisted.buffers
          .get(id)
          .flatMap(buffer =>
            settled.runtime.languageService.diagnosticsState.diagnostics.get(SpellChecker.diagnosticsUri(buffer))
          )
          .fold(0)(_.length)
        assert(marks > 0, "the spell pass marked none of the varied manuscript's misspellings")
      ,
      run = fresh =>
        val _ = fresh.firstFrame(variedManuscript)
        fresh.settled()
    )

  private def navigation()(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val (stateManager, bufferId) = session(NovelManuscript.midChapterLine(TypingChapter))
    def caretLine: Option[Int] =
      stateManager.getCurrentState
        .unsafeRunSync()
        .persisted
        .buffers
        .get(bufferId)
        .flatMap(_.editing.cursorPositions.headOption)
        .map(_.line)
    def apply(events: List[Event]): Unit = events.foreach(event => stateManager.applyEvent(event).unsafeRunSync())
    def goTo(line: Int): List[Event] =
      OpenGotoLine :: (line + 1).toString.toList.map(ModalInsertChar(_)) ::: List(ModalSubmit)
    lazy val far    = NovelManuscript.headingLine(FarChapter)
    lazy val near   = NovelManuscript.headingLine(NearChapter)
    val nextHeading = List(RunCommand("next-document-symbol"))
    val back        = List(RunCommand("previous-document-symbol"))
    BenchmarkRunner.Benchmark.sharing((stateManager, bufferId, far, near))(
      List(
        BenchmarkRunner.Benchmark(
          "novel.page_down",
          3,
          20,
          () =>
            val before = caretLine
            apply(List(PageDown))
            val moved = caretLine
            apply(List(PageUp))
            assert(
              moved.exists(m => before.exists(_ < m)) && caretLine == before,
              s"the caret did not page down and back: $before -> $moved -> $caretLine"
            )
          ,
          () => apply(List(PageDown, PageUp))
        ),
        BenchmarkRunner.Benchmark(
          "novel.jump.far_chapter",
          BenchmarkIterationCounts.GoToLineWarmups,
          BenchmarkIterationCounts.GoToLine,
          () =>
            val start = caretLine
            apply(goTo(far))
            val jumped = caretLine
            apply(goTo(near))
            val returned = caretLine
            start.foreach(line => apply(goTo(line)))
            assert(
              jumped.contains(far) && returned.contains(near),
              s"go to line landed on $jumped then $returned, not chapter $FarChapter's heading ($far) then $near"
            )
          ,
          () => apply(goTo(far) ::: goTo(near)),
          minBatch = BenchmarkIterationCounts.GoToLineBatch
        ),
        BenchmarkRunner.Benchmark(
          "novel.jump.next_heading",
          3,
          20,
          () =>
            val before = caretLine
            apply(nextHeading)
            val moved = caretLine
            apply(back)
            assert(
              moved.exists(m => before.exists(_ < m)) && moved.exists(line =>
                NovelManuscript.markdown.linesIterator.drop(line).nextOption().exists(_.startsWith("#"))
              ),
              s"next heading moved the caret from $before to $moved, which is not a heading"
            )
          ,
          () => apply(nextHeading ::: back)
        )
      )
    )

  private def firstPageDownCold()(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    def wrappedAhead()(using StateManagerOwner): FirstPageDownBenchmarks.Session =
      val ahead                    = ObservedWrapAhead()
      val (stateManager, bufferId) = session(NovelManuscript.midChapterLine(TypingChapter), ahead.into)
      ahead.awaitLatest.unsafeRunSync()
      FirstPageDownBenchmarks.Session(stateManager, bufferId)
    BenchmarkRunner.Benchmark.fresh("novel.first_page_down_cold", 5, 12)(wrappedAhead())(
      verify = cold =>
        val before = cold.caretLine
        cold.pageDown()
        val after = cold.caretLine
        assert(after.zip(before).exists(_ > _), s"the first PageDown did not move the caret: $before -> $after")
      ,
      run = _.pageDown()
    )

  private def shownTop(state: AppState, bufferId: BufferId): Option[(Int, Int)] =
    state.persisted.buffers.get(bufferId).map(buffer => (buffer.viewport.topLine, buffer.viewport.topVisualLine))

  /** The first wheel step of a session, mid-manuscript: no line below the pane has been measured yet. */
  private def firstWheelStep()(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh("novel.first_wheel_step", 5, 12)(
      session(NovelManuscript.midChapterLine(TypingChapter))
    )(verify = verifyWheelStep, run = wheelStep)

  /** The same step as the app takes it: the page has been drawn, and the rows past it wrapped in the pause after. */
  private def firstWheelStepAsDrawn()(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    def drawn(): (StateManager, BufferId) =
      val ahead                    = ObservedWrapAhead()
      val (stateManager, bufferId) = session(NovelManuscript.midChapterLine(TypingChapter), ahead.into)
      val _                        = Drawn(stateManager, bufferId)
      ahead.awaitLatest.unsafeRunSync()
      stateManager -> bufferId
    BenchmarkRunner.Benchmark.fresh("novel.first_wheel_step.as_drawn", 5, 12)(drawn())(
      verify = verifyWheelStep,
      run = wheelStep
    )

  private def wheelStep(fresh: (StateManager, BufferId))(using IORuntime): AppState =
    val (stateManager, _) = fresh
    (stateManager.applyEvent(ScrollDown(1)) >> stateManager.getCurrentState).unsafeRunSync()

  private def verifyWheelStep(fresh: (StateManager, BufferId))(using IORuntime): Unit =
    val before = shownTop(fresh._1.getCurrentState.unsafeRunSync(), fresh._2)
    val after  = shownTop(wheelStep(fresh), fresh._2)
    assert(before.isDefined && before != after, s"the first wheel step left the view at $after")

  /** A session with its own frames, which has drawn the page it opened on. */
  final private class Drawn(val stateManager: StateManager, val bufferId: BufferId)(using IORuntime):
    private val frames = LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches)
    private val shown  = AtomicReference(state)
    val _              = frames.render(shown.get, Damage.Everything)

    def state: AppState = stateManager.getCurrentState.unsafeRunSync()

    def apply(events: List[Event]): Unit = events.foreach(stateManager.applyEvent(_).unsafeRunSync())

    /** The frame of whatever was applied since the last one. */
    def frame(): FramePixels =
      val next  = state
      val drawn = frames.render(next, DamageProducer.forTransition(shown.getAndSet(next), next))
      drawn

    def presented(): Unit =
      stateManager.getModel
        .flatMap(model => stateManager.runtimeLifecycle.framePresented(model.commits))
        .unsafeRunSync()

  private lazy val farChapterLine = NovelManuscript.headingLine(FarChapter)

  /** Go to Line, its number typed and Enter not yet pressed, over a page already drawn. */
  private def askedForFarChapter(drawn: Drawn): Drawn =
    drawn.apply(OpenGotoLine :: (farChapterLine + 1).toString.toList.map(ModalInsertChar(_)))
    val _ = drawn.frame()
    drawn

  private def jump(drawn: Drawn): FramePixels =
    drawn.apply(List(ModalSubmit))
    drawn.frame()

  private def verifyJump(drawn: Drawn): Unit =
    val pixels = jump(drawn)
    val caret  = drawn.state.persisted.buffers.get(drawn.bufferId).flatMap(_.editing.cursorPositions.headOption)
    assert(
      caret.exists(_.line == farChapterLine),
      s"the jump landed on $caret, not chapter $FarChapter's heading at $farChapterLine"
    )
    assert(LaptopFrameBenchmarks.hasPixels(pixels), "the jump's frame drew nothing")

  /** Go to Line to a chapter this session has not shown, through to its frame: all its text is laid out and shaped. */
  private def jumpToUnseenChapter()(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    def asked(): Drawn =
      val (stateManager, bufferId) = session(NovelManuscript.midChapterLine(TypingChapter))
      askedForFarChapter(Drawn(stateManager, bufferId))
    BenchmarkRunner.Benchmark.fresh("novel.jump.unseen_chapter", 5, 12)(asked())(verify = verifyJump, run = jump)

  /** The same jump with the app's prefetch on, and a pause before Enter long enough for it to lay the chapter out. */
  private def jumpAfterAPause()(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    def paused(): Drawn =
      val warmed = LinkedBlockingQueue[AppState]()
      val (stateManager, bufferId) = session(
        NovelManuscript.midChapterLine(TypingChapter),
        scenePrefetch = caches =>
          val warm = NextPageText.warmer(caches)
          ScenePrefetch.into(
            caches.wrappedLines,
            caches.authoritativeScene,
            (page, current) =>
              warm(page, current)
              warmed.put(page.state)
          )
      )
      val drawn = askedForFarChapter(Drawn(stateManager, bufferId))
      awaitCaretOn(farChapterLine, warmed)
      drawn
    BenchmarkRunner.Benchmark.fresh("novel.jump.unseen_chapter.after_a_pause", 5, 12)(paused())(
      verify = verifyJump,
      run = jump
    )

  @annotation.tailrec
  private def awaitCaretOn(line: Int, warmed: LinkedBlockingQueue[AppState]): Unit =
    val state = Option(warmed.poll(30, TimeUnit.SECONDS)).getOrElse(sys.error(s"line $line was never laid out ahead"))
    if !state.activeBuffer.exists(_.editing.cursorPositions.exists(_.line == line)) then awaitCaretOn(line, warmed)

  /** Find as you type on the manuscript (#3225): the search a key makes for the match nearest the caret, the one for
    * every match once the query settles, and the frame of a preview that takes the view to a chapter the session has
    * not shown, the caret left where it was.
    */
  private def findAsYouType()(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val content       = Rope(NovelManuscript.markdown)
    lazy val anchor        = content.lineColumnToOffset(NovelManuscript.midChapterLine(TypingChapter), 0)
    def search(limit: Int) = FindSearch.search(content, "harbour", FindOptions.default, anchor, limit)
    List(
      BenchmarkRunner.Benchmark(
        "novel.find.search.nearest",
        5,
        20,
        () => assert(search(1).results.size == 1, "the nearest search found no match"),
        () => search(1)
      ),
      BenchmarkRunner.Benchmark(
        "novel.find.search.all",
        3,
        12,
        () => assert(search(FindSearch.MatchLimit).results.size > 100, "the full search found too few matches"),
        () => search(FindSearch.MatchLimit)
      ),
      previewOnUnseenPage()
    )

  /** A query typed mid-chapter whose nearest match is a far chapter's heading, and that match's preview, laid out the
    * way the find search lands it; the state manager only builds the session, so no debounced search lands mid-row.
    */
  final private class FindPreview(stateManager: StateManager, bufferId: BufferId)(using IORuntime):
    private val frames = LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches)
    private val query  = s"Chapter $FarChapter:"

    val typed: AppState =
      val start  = stateManager.getCurrentState.unsafeRunSync()
      val paneId = start.persisted.layout.activeEditorPaneId.getOrElse(PaneId(0))
      query.foldLeft(EditorEventReducer.reduce(OpenFind, paneId, start).state)((state, char) =>
        ModalEventReducer.reduce(ModalType.Find, ModalInsertChar(char), state).state
      )

    val _ = frames.render(typed, Damage.Everything)

    val previewed: AppState =
      val surfaceId = typed.modalSurface.map(_.id).getOrElse(sys.error("find did not open"))
      val buffer    = typed.persisted.buffers(bufferId)
      val caret     = buffer.editing.cursorPositions.head
      val asked = FindSearchRequest(
        surfaceId,
        bufferId,
        query,
        buffer.document.content,
        FindOptions.default,
        buffer.document.content.lineColumnToOffset(caret.line, caret.column),
        FindSearchPurpose.Preview
      )
      val nearest = FindSearch.search(asked.content, query, asked.options, asked.anchor, limit = 1)
      FindViewport.showingMatch(
        ModalEventReducer.applyFindSearchResults(typed, asked, nearest.results, nearest.capped),
        bufferId
      )

    def frame(): FramePixels = frames.render(previewed, DamageProducer.forTransition(typed, previewed))

  private def previewOnUnseenPage()(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    lazy val far = NovelManuscript.headingLine(FarChapter)
    def asked(): FindPreview =
      val (stateManager, bufferId) = session(NovelManuscript.midChapterLine(TypingChapter))
      FindPreview(stateManager, bufferId)
    BenchmarkRunner.Benchmark.fresh("novel.find.preview_frame.unseen_page", 5, 12)(asked())(
      verify = preview =>
        val view   = preview.previewed.persisted.buffers.values.map(_.viewport).toList
        val pixels = preview.frame()
        assert(
          view.exists(shown => far >= shown.topLine && far < shown.topLine + shown.visibleLines),
          s"the preview did not take the view to chapter $FarChapter's heading at $far: $view"
        )
        assert(LaptopFrameBenchmarks.hasPixels(pixels), "the preview's frame drew nothing")
      ,
      run = _.frame()
    )

  /** How often a held key repeats. */
  private val KeyRepeat = 33.millis

  /** The frame of a page reached with PageDown held: the pages before it came at the key's own pace, each presented as
    * soon as it was drawn, so what the session prepared for this one is what it had time to.
    */
  private def heldPageDownFrame()(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    def held(): Drawn =
      val (stateManager, bufferId) = session(
        NovelManuscript.midChapterLine(TypingChapter),
        WrapAhead.into,
        caches => ScenePrefetch.into(caches.wrappedLines, caches.authoritativeScene, NextPageText.warmer(caches))
      )
      val drawn = Drawn(stateManager, bufferId)
      List.fill(3)(()).foreach { _ =>
        val page = IO.blocking {
          drawn.apply(List(PageDown))
          val _ = drawn.frame()
          drawn.presented()
        }
        page.both(IO.sleep(KeyRepeat)).void.unsafeRunSync()
      }
      drawn.apply(List(PageDown))
      drawn
    BenchmarkRunner.Benchmark.fresh("novel.held_page_down_frame_2x.skia_raster", 5, 12)(held())(
      verify = drawn => assert(LaptopFrameBenchmarks.hasPixels(drawn.frame()), "the held page's frame drew nothing"),
      run = _.frame()
    )

  /** The outline and word count a refresh reads after a keystroke: each of [[OutlineEdits]] copies of the manuscript
    * has one more word typed into chapter 15 than the last, and is read for the first time since that edit.
    */
  private def outlineAfterEdit(): BenchmarkRunner.Benchmark =
    lazy val edits =
      val opened = Buffer.fromString(BufferId(1), NovelManuscript.markdown)
      val start  = opened.copy(document = opened.document.copy(language = Some(LanguageId.Markdown)))
      val line   = NovelManuscript.midChapterLine(TypingChapter)
      Vector.iterate(start, OutlineEdits) { buffer =>
        val content = buffer.document.content
        val at      = content.lineColumnToOffset(line, 40)
        val typed   = Rope(content.sliceString(0, at) + " word" + content.sliceString(at, content.weight))
        buffer.copy(document = buffer.document.edited(typed, ChangeSet.single(content.weight, at, at, " word")))
      }
    val next = AtomicInteger(0)
    def read(buffer: Buffer) =
      (DocumentOutline.forBuffer(buffer), TextStatistics.of(buffer.document.content))
    lazy val headings = NovelManuscript.markdown.linesIterator.count(_.startsWith("#"))
    BenchmarkRunner.Benchmark.building((edits, headings))(
      BenchmarkRunner.Benchmark(
        "novel.outline.after_edit",
        3,
        20,
        () =>
          val (outline, before) = read(edits(0))
          val (_, after)        = read(edits(1))
          assert(outline.size == headings, s"the outline lists ${outline.size} headings, not the $headings written")
          assert(
            after.wordCount == before.wordCount + 1,
            s"a typed word moved the count from ${before.wordCount} to ${after.wordCount}"
          )
        ,
        () => read(edits(Math.floorMod(next.getAndIncrement(), OutlineEdits)))
      )
    )

end NovelBenchmarks
