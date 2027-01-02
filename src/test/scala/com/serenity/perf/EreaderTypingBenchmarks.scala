package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.config.{AppConfig, WrapColumn}
import com.serenity.diagnostics.FrameCounter
import com.serenity.keystroke.events.ResizeEvent
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.manager.{DamageProducer, StateManager}
import com.serenity.state.models.{Damage, HeadingIdentity, NoteKey, Notes}
import com.serenity.testkit.{StateManagerOwner, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.ViewportSize

/** A typing frame in an e-reader pane: 40-cell columns, each with its own line-number rail (#1863). The keystroke
  * reflows its paragraph, which wraps into some sixteen rows across the columns; every other row, and its rail band, is
  * kept. The same frame with chapter ghosts on, in the e-reader pane and in a single-column one, where the ghost rows
  * are drawn too.
  */
private[perf] object EreaderTypingBenchmarks:

  given Balance = Balance.default

  private val MaxRowsDrawn = 20L

  /** The paragraph [[LaptopFrameBenchmarks.proseStateManager]] types into; the ghosted manuscripts type into the same
    * one, since paragraphs differ in length and so in how many rows a keystroke reflows.
    */
  private val ProseTypingLine = 150

  private[perf] val config =
    AppConfig.conventional.withColumnMode(true).withWrapColumn(WrapColumn.Cells(40)).withLineNumbers(true)

  private[perf] val singleColumnConfig = AppConfig.conventional

  /** A manuscript whose first chapter is empty under a chapter note, so its blank lines carry the note's ghost, ahead
    * of the prose typed into.
    */
  private[perf] def ghostedStateManager(config: AppConfig, grid: ViewportSize = LaptopFrameBenchmarks.viewport)(using
    IORuntime,
    StateManagerOwner
  ) =
    val chapterOpening = "# Chapter 1: Storm\n\n\n\n"
    val manuscript     = chapterOpening + BenchmarkFixtures.loremIpsumProse(300)
    val (stateManager, manuscriptId) =
      LaptopFrameBenchmarks.stateManagerHolding(
        manuscript,
        config,
        cursorLine = ProseTypingLine + chapterOpening.count(_ == '\n'),
        cursorColumn = 40,
        grid = grid
      )
    val noteId = stateManager.createBuffer("Gale hits\nLiz leaves", None).unsafeRunSync()
    stateManager
      .updateState { state =>
        val owner = state.persisted.buffers(manuscriptId)
        val annotated = owner.copy(
          document = owner.document.copy(language = Some(LanguageId.Markdown)),
          annotations =
            owner.annotations.copy(notes = Map(NoteKey.Chapter(HeadingIdentity("storm", 0)) -> Notes(noteId)))
        )
        state.copy(
          persisted = state.persisted.copy(buffers =
            state.persisted.buffers
              .updated(manuscriptId, annotated)
              .updated(noteId, state.persisted.buffers(noteId).copy(hidden = true))
          ),
          runtime = state.runtime.copy(chapterGhostsVisible = true)
        )
      }
      .unsafeRunSync()
    stateManager

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    typingBenchmark(
      "laptop.render.typing_frame_2x.ereader_railed.skia_raster",
      LaptopFrameBenchmarks.proseStateManager(config = config)._1
    ) ::
      typingBenchmark("laptop.render.typing_frame_2x.ereader_railed_ghosts.skia_raster", ghostedStateManager(config)) ::
      typingBenchmark(
        "laptop.render.typing_frame_2x.chapter_ghosts.skia_raster",
        ghostedStateManager(singleColumnConfig)
      ) ::
      freshTypingBenchmark(
        "laptop.render.typing_frame_2x.ereader_railed_fresh_text.skia_raster",
        LaptopFrameBenchmarks.proseStateManager(config = config)._1
      ) :: Nil

  /** The cells the laptop's window holds in `config`'s code font. */
  private[perf] def gridOf(config: AppConfig): ViewportSize =
    val cell = TestMeasure.cellMetrics(FontLoader.previewCodeSpec(config.editorConfig.fontConfig))
    ViewportSize(
      LaptopFrameBenchmarks.LogicalWidthPx / cell.charWidth,
      LaptopFrameBenchmarks.LogicalHeightPx / cell.lineHeight
    )

  /** `stateManager` told how many cells its window holds, as a window tells the app. */
  private def inItsWindow(stateManager: StateManager)(using IORuntime): StateManager =
    stateManager.getCurrentState
      .flatMap(state => stateManager.applyEvent(ResizeEvent(gridOf(state.persisted.config))))
      .unsafeRunSync()
    stateManager

  /** Frames in the fonts and on the grid `config` lays text out with. In others the paragraph typed into wraps to other
    * rows than the view was placed by, and it can lie outside the pane: the frame then times a keystroke that draws no
    * text.
    */
  private def framesFor(config: AppConfig): LaptopFrameBenchmarks.PersistingFrames =
    val fonts = config.editorConfig.fontConfig
    val code  = FontLoader.previewCodeSpec(fonts)
    LaptopFrameBenchmarks.PersistingFrames(
      code,
      FontLoader.previewTextSpec(fonts),
      TestMeasure.cellMetrics(code),
      gridOf(config),
      presents = true
    )

  private def assertRedrawsTypedText(rowsDrawn: Long): Unit =
    assert(rowsDrawn > 0L, "the typing frame drew no row of text: what was typed is not on screen")
    assert(rowsDrawn <= MaxRowsDrawn, s"the typing frame redrew $rowsDrawn rows, more than the $MaxRowsDrawn allowed")

  /** Keystrokes typed ahead into the paragraph for [[freshTypingBenchmark]]'s ring of frames. */
  private val FreshKeystrokes = 256

  /** Typing as a writer types: every frame shows text no earlier frame showed, so no row of it was painted before. The
    * frames run through a ring of [[FreshKeystrokes]] keystrokes typed ahead, one after another, and back to the first
    * from the last; a row is long forgotten by the time the ring comes round to it again. [[typingBenchmark]]
    * alternates two states, where every row a frame shows was painted two frames before, so a frame that leans on what
    * it remembers of a row can look faster there than it is while typing (#3102).
    */
  private[perf] def freshTypingBenchmark(name: String, stateManager: => StateManager)(using
    IORuntime
  ): BenchmarkRunner.Benchmark =
    lazy val states     = FreshTyping.statesOf(inItsWindow(stateManager), FreshKeystrokes)
    lazy val steps      = FreshTyping.ring(states)
    lazy val frames     = framesFor(states.head.persisted.config)
    lazy val firstFrame = frames.render(states.last, Damage.Everything)

    def next(): FramePixels =
      val (state, damage) = steps.next()
      frames.render(state, damage)

    def rowsDrawn(): Long =
      frames.counting {
        val _ = next()
        frames.lastFrame(FrameCounter.RowsDrawn)
      }

    BenchmarkRunner.Benchmark.building((states, steps, frames, firstFrame))(
      BenchmarkRunner.Benchmark(
        name,
        2,
        12,
        () =>
          assert(LaptopFrameBenchmarks.hasPixels(next()), "typing frame drew nothing")
          val drawn = rowsDrawn()
          assertRedrawsTypedText(drawn)
        ,
        () => next()
      )
    )

  private[perf] def typingBenchmark(name: String, stateManager: => StateManager)(using
    IORuntime
  ): BenchmarkRunner.Benchmark =
    lazy val (before, after) = TypingTransition.of(inItsWindow(stateManager))
    lazy val forward         = DamageProducer.forTransition(before, after)
    lazy val backward        = DamageProducer.forTransition(after, before)
    lazy val frames          = framesFor(before.persisted.config)
    lazy val steps           = Iterator.continually(List(after -> forward, before -> backward)).flatten
    lazy val firstFrame      = frames.render(before, Damage.Everything)

    def next(): FramePixels =
      val (state, damage) = steps.next()
      frames.render(state, damage)

    def rowsDrawn(): Long =
      frames.counting {
        val _ = next()
        frames.lastFrame(FrameCounter.RowsDrawn)
      }

    BenchmarkRunner.Benchmark.building((before, after, forward, backward, frames, steps, firstFrame))(
      BenchmarkRunner.Benchmark(
        name,
        2,
        12,
        () =>
          assert(forward != Damage.Everything, "typing damaged the whole frame")
          assert(LaptopFrameBenchmarks.hasPixels(next()), "typing frame drew nothing")
          val drawn = rowsDrawn()
          assertRedrawsTypedText(drawn)
        ,
        () => next()
      )
    )
