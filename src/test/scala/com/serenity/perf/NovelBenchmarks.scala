package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import cats.effect.unsafe.IORuntime
import com.serenity.document.DocumentOutline
import com.serenity.keystroke.events.{Event, ModalInsertChar, ModalSubmit, OpenGotoLine, PageDown, PageUp, RunCommand}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.manager.{StateManager, WrapAhead}
import com.serenity.state.models.{AppState, Buffer, BufferId, Damage, PaneId}
import com.serenity.testkit.StateManagerOwner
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
    openFirstFrame() :: LaptopFrameBenchmarks.typingBenchmark(
      "novel.typing.mid_chapter",
      session(NovelManuscript.midChapterLine(TypingChapter))
    ) :: EreaderTypingBenchmarks.typingBenchmark(
      "novel.typing_frame_2x.mid_chapter.skia_raster",
      session(NovelManuscript.midChapterLine(TypingChapter))._1
    ) :: navigation() ::: firstPageDownCold() :: outlineAfterEdit() :: Nil

  private def session(
    caretLine: Int,
    wrapAhead: WrappedLineCache => WrapAhead = _ => WrapAhead.none
  )(using IORuntime, StateManagerOwner): (StateManager, BufferId) =
    LaptopFrameBenchmarks.stateManagerHolding(
      NovelManuscript.markdown,
      cursorLine = caretLine,
      cursorColumn = 40,
      wrapAhead = wrapAhead,
      language = Some(LanguageId.Markdown)
    )

  /** A session showing an empty buffer, into which the manuscript is opened. */
  final private class Opening(val stateManager: StateManager, val frames: LaptopFrameBenchmarks.PersistingFrames)(using
      IORuntime
  ):

    /** The manuscript opened into the pane, its first frame drawn, and its first analyses (the spell pass among them)
      * run to the end.
      */
    def open(): (AppState, BufferId, FramePixels) =
      val (opened, id) = (for
        id    <- stateManager.createBuffer(NovelManuscript.markdown, None)
        _     <- stateManager.updateState(LaptopFrameBenchmarks.inLanguage(id, Some(LanguageId.Markdown)))
        state <- stateManager.getCurrentState
        paneId = state.persisted.layout.activeEditorPaneId.getOrElse(PaneId(0))
        _      <- stateManager.setBufferForPane(paneId, id)
        opened <- stateManager.getCurrentState
      yield opened -> id).unsafeRunSync()
      val pixels = frames.render(opened, Damage.Everything)
      stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      (opened, id, pixels)

  private def openFirstFrame()(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh("novel.open.first_frame", 2, 8) {
      val (stateManager, _) = LaptopFrameBenchmarks.stateManagerHolding("")
      Opening(stateManager, LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches))
    }(
      verify = opening =>
        val (state, id, pixels) = opening.open()
        val shown               = state.persisted.buffers.get(id)
        val firstLine           = shown.flatMap(_.document.content.getLine(0))
        assert(
          state.persisted.layout.editorPanes.values.exists(_.bufferId.contains(id)),
          "the manuscript is not in the pane"
        )
        assert(
          shown.exists(_.viewport.topLine == 0) && firstLine.contains(NovelManuscript.chapterHeading(1)),
          s"the first frame does not show chapter 1's heading: top line ${shown.map(_.viewport.topLine)}, $firstLine"
        )
        assert(LaptopFrameBenchmarks.hasPixels(pixels), "the first frame drew nothing")
      ,
      run = _.open()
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
    val far         = NovelManuscript.headingLine(FarChapter)
    val near        = NovelManuscript.headingLine(NearChapter)
    val nextHeading = List(RunCommand("next-document-symbol"))
    val back        = List(RunCommand("previous-document-symbol"))
    BenchmarkRunner.Benchmark.sharing((stateManager, bufferId))(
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
    def wrappedAhead(): FirstPageDownBenchmarks.Session =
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
    val headings = NovelManuscript.markdown.linesIterator.count(_.startsWith("#"))
    BenchmarkRunner.Benchmark.building(edits)(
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
