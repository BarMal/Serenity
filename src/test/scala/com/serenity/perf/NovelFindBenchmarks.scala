package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.keystroke.events.{ModalInsertChar, OpenFind}
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.manager.{DamageProducer, FindViewport, StateManager}
import com.serenity.state.models.{
  AppState,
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
import com.serenity.testkit.StateManagerOwner

private[perf] object NovelFindBenchmarks:

  given Balance = Balance.default

  /** Find as you type on the manuscript (#3225): the search a key makes for the match nearest the caret, the one for
    * every match once the query settles, and the frame of a preview that takes the view to a chapter the session has
    * not shown, the caret left where it was.
    */
  def apply(typingChapter: Int, farChapter: Int, session: Int => StateManagerOwner ?=> (StateManager, BufferId))(using
    IORuntime
  ): List[BenchmarkRunner.Benchmark] =
    lazy val content       = Rope(NovelManuscript.markdown)
    lazy val anchor        = content.lineColumnToOffset(NovelManuscript.midChapterLine(typingChapter), 0)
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
      previewOnUnseenPage(typingChapter, farChapter, session)
    )

  /** A query typed mid-chapter whose nearest match is a far chapter's heading, and that match's preview, laid out the
    * way the find search lands it; the state manager only builds the session, so no debounced search lands mid-row.
    */
  final private class FindPreview(stateManager: StateManager, bufferId: BufferId, farChapter: Int)(using IORuntime):
    private val frames = LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches, presents = true)
    private val query  = s"Chapter $farChapter:"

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

  private def previewOnUnseenPage(
    typingChapter: Int,
    farChapter: Int,
    session: Int => StateManagerOwner ?=> (StateManager, BufferId)
  )(using IORuntime): BenchmarkRunner.Benchmark =
    lazy val far = NovelManuscript.headingLine(farChapter)
    def asked()(using StateManagerOwner): FindPreview =
      val (stateManager, bufferId) = session(NovelManuscript.midChapterLine(typingChapter))
      FindPreview(stateManager, bufferId, farChapter)
    BenchmarkRunner.Benchmark.fresh("novel.find.preview_frame.unseen_page", 5, 12)(asked())(
      verify = preview =>
        val view   = preview.previewed.persisted.buffers.values.map(_.viewport).toList
        val pixels = preview.frame()
        assert(
          view.exists(shown => far >= shown.topLine && far < shown.topLine + shown.visibleLines),
          s"the preview did not take the view to chapter $farChapter's heading at $far: $view"
        )
        assert(LaptopFrameBenchmarks.hasPixels(pixels), "the preview's frame drew nothing")
      ,
      run = _.frame()
    )
