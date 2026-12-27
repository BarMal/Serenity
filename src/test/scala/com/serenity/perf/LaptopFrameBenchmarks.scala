package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import com.serenity.config.AppConfig
import com.serenity.diagnostics.{FrameCounter, FrameCounts}
import com.serenity.keystroke.events.{
  DeleteBackward,
  Event,
  InsertChar,
  MoveDown,
  MoveUp,
  PageDown,
  PageUp,
  ResizeEvent,
  ScrollDown
}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.spellcheck.DictionaryCache
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.manager.{CursorViewport, DamageProducer, RenderCaches, StateManager, WrapAhead}
import com.serenity.state.models.*
import com.serenity.testkit.{StateManagerOwner, TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{CellMetrics, PanelPosition, ViewportSize, WrappedLineCache}
import com.serenity.ui.renderer.{
  FontSpec,
  FrameOutput,
  FramePlan,
  RendererEntryPoints,
  RendererFramePlanner,
  ScreenIdentity
}
import com.serenity.ui.terminal.SwingWindow
import com.serenity.{
  ChromeOn,
  DockedPanelFixtures,
  FrameBackend,
  FramePixels,
  SkiaFrames,
  TestTemp,
  setBufferForPane,
  setCursorPosition
}
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** The editor at the size issue #1798's laptop runs it: a 1500x1000 logical window at 2x device scale, showing
  * word-wrapped lorem ipsum prose under the app's own default config.
  *
  * The other render benchmarks use a 120x40-cell viewport and a no-wrap config, which kept a full frame near a
  * millisecond while a real session at this size spent tens of milliseconds per keystroke. These measure the same
  * stages `ui.render.frame_timing` reports in the running app -- applying input through the `StateManager`, drawing a
  * frame, and Swing painting it -- so CI numbers and laptop logs can be compared stage by stage.
  */
private[perf] object LaptopFrameBenchmarks:

  given Balance = Balance.default

  val LogicalWidthPx  = 1500
  val LogicalHeightPx = 1000
  val DeviceScale     = 2.0

  /** The rows a damaged frame may redraw: the typed row with a row of margin either side and the rows its reflow moves,
    * and the rows a three-line wheel scroll uncovers with the same margin.
    */
  val MaxTypingRowsDrawn = 6L
  val MaxScrollRowsDrawn = 12L

  private[perf] val codeFont    = TestFontSpecs.logical("Monospaced", 12f)
  private[perf] val textFont    = TestFontSpecs.logical("Serif", 14f)
  private[perf] val cellMetrics = TestMeasure.cellMetrics(codeFont)
  private[perf] val viewport =
    ViewportSize(LogicalWidthPx / cellMetrics.charWidth, LogicalHeightPx / cellMetrics.lineHeight)
  private val bufferId = BufferId(1)

  def proseState: AppState = proseStateOf(BenchmarkFixtures.loremIpsumProse(paragraphs = 300))

  def proseStateOf(text: String): AppState = LaptopProse.stateOf(text, viewport, bufferId)

  def proseWithPinnedPanelState: AppState =
    DockedPanelFixtures.dock(
      proseState,
      SurfaceId("outline"),
      SurfaceContent.Outline(Nil),
      PanelPosition.Right,
      40
    )

  /** A frame buffer at the window's device size; reused across iterations, as the app's own image pool does. */
  def frameImage(): FramePixels =
    SkiaFrames.newFrame(math.ceil(LogicalWidthPx * DeviceScale).toInt, math.ceil(LogicalHeightPx * DeviceScale).toInt)

  def renderedFrame(
    state: AppState,
    caches: RenderCaches,
    image: FramePixels,
    cursorVisible: Boolean = true
  ): FramePixels =
    val surface = SkiaFrames.surfaceOver(
      image,
      cellMetrics,
      codeFont,
      LogicalWidthPx,
      LogicalHeightPx,
      DeviceScale,
      persists = false,
      caches
    )
    RendererEntryPoints.render(
      state,
      cursorVisible,
      surface,
      viewport,
      codeFont,
      textFont,
      cellMetrics,
      None,
      caches
    )
    image

  private[perf] def hasPixels(frame: FramePixels): Boolean =
    val row = frame.heightPx / 2
    (0 until frame.widthPx).exists(x => frame.rgbAt(x, row) != frame.rgbAt(0, row))

  def benchmarks(presentWindow: => SwingWindow)(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val transitions = interactionTransitions
    renderBenchmarks ++ interactionBenchmarks(
      transitions
    ) ++ LigatureTypingBenchmarks.benchmarks ++ MixedScriptTypingBenchmarks.benchmarks ++ PinnedPanelBenchmarks.benchmarks ++ EreaderTypingBenchmarks.benchmarks ++ DiagnosticGutterBenchmarks.benchmarks ++ inputBenchmarks ++ typingBenchmarks ++
      LaptopPresentBenchmarks.benchmarks(presentWindow) ++ skiaInteractionBenchmarks(transitions) ++
      FreshPageDownFrames.benchmarks ++ GuiColdFrames.benchmarks

  private def renderBenchmarks: List[BenchmarkRunner.Benchmark] =
    lazy val caches     = TestMeasure.renderCaches()
    lazy val prose      = proseState
    lazy val withPanel  = proseWithPinnedPanelState
    lazy val proseImage = frameImage()
    lazy val panelImage = frameImage()
    BenchmarkRunner.Benchmark.sharing((caches, prose, withPanel, proseImage, panelImage))(
      List(
        BenchmarkRunner.Benchmark(
          "laptop.render.prose_frame_2x.skia_raster",
          2,
          8,
          () => assert(hasPixels(renderedFrame(prose, caches, proseImage)), "prose frame drew nothing"),
          () => renderedFrame(prose, caches, proseImage)
        ),
        BenchmarkRunner.Benchmark(
          "laptop.render.prose_frame_2x.pinned_panel_frosted.skia_raster",
          2,
          8,
          () => assert(hasPixels(renderedFrame(withPanel, caches, panelImage)), "panel frame drew nothing"),
          () => renderedFrame(withPanel, caches, panelImage)
        )
      )
    )

  /** A live `StateManager` holding the prose, set up the way the StateManager specs do it: a hand-built `AppState`
    * swapped in wholesale can fail validation, and then every applied event is rejected and nothing is measured. It is
    * resized to the laptop grid (the StateManager otherwise wraps at its 80x24 default) and scrolled so the cursor is
    * on screen, since off-screen editing skips work a real session pays for.
    */
  private[perf] def proseStateManager(
    paragraphs: Int = 300,
    config: AppConfig = ChromeOn.config,
    cursorLine: Int = 150,
    dictionaryCache: Option[DictionaryCache] = None,
    grid: ViewportSize = viewport,
    wrapAhead: WrappedLineCache => WrapAhead = _ => WrapAhead.none,
    scenePrefetch: RenderCaches => WrapAhead = _ => WrapAhead.none
  )(using IORuntime, StateManagerOwner): (StateManager, BufferId) =
    stateManagerHolding(
      BenchmarkFixtures.loremIpsumProse(paragraphs),
      config,
      cursorLine,
      cursorColumn = 40,
      dictionaryCache,
      grid,
      wrapAhead,
      scenePrefetch
    )

  /** [[proseStateManager]] over any `text`, with the cursor placed at `cursorLine`, `cursorColumn`. */
  private[perf] def stateManagerHolding(
    text: String,
    config: AppConfig = ChromeOn.config,
    cursorLine: Int = 0,
    cursorColumn: Int = 0,
    dictionaryCache: Option[DictionaryCache] = None,
    grid: ViewportSize = viewport,
    wrapAhead: WrappedLineCache => WrapAhead = _ => WrapAhead.none,
    scenePrefetch: RenderCaches => WrapAhead = _ => WrapAhead.none,
    language: Option[LanguageId] = None
  )(using IORuntime, StateManagerOwner): (StateManager, BufferId) =
    given LoggerFactory[IO] = NoOpFactory[IO]
    val sessionRoot         = TestTemp.directory("serenity-laptop-benchmarks")
    val stateManager = summon[StateManagerOwner].own(
      StateManager(
        NoOpLogger[IO],
        sessionRootOverride = Some(sessionRoot),
        dictionaryCache = dictionaryCache.getOrElse(WarmDictionary.cacheFor(config)),
        layoutMeasurerFor = TestMeasure.layoutMeasurerFor,
        wrapAhead = wrapAhead,
        scenePrefetch = scenePrefetch
      )
    )
    val proseBufferId = (for
      _       <- stateManager.updateState(state => state.copy(persisted = state.persisted.copy(config = config)))
      created <- stateManager.createBuffer(text, None)
      _       <- stateManager.updateState(inLanguage(created, language))
      state   <- stateManager.getCurrentState
      paneId = state.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, created)
      _ <- stateManager.applyEvent(ResizeEvent(grid))
      _ <- stateManager.setCursorPosition(paneId, cursorLine, cursorColumn)
      _ <- stateManager.updateState(scrolledToCursor(created))
      // Every fixture is built before the first benchmark is timed, so an analysis still running here would overlap it.
      _ <- stateManager.runtimeLifecycle.awaitEffects
    yield created).unsafeRunSync()
    (stateManager, proseBufferId)

  /** `state` with buffer `id` read as `language`, as opening a file of that kind reads it. */
  private[perf] def inLanguage(id: BufferId, language: Option[LanguageId])(state: AppState): AppState =
    state.persisted.buffers.get(id).filter(_ => language.nonEmpty) match
      case Some(buffer) =>
        val read = buffer.copy(document = buffer.document.copy(language = language))
        state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers.updated(id, read)))
      case None => state

  private[perf] def scrolledToCursor(id: BufferId)(state: AppState): AppState =
    state.persisted.buffers.get(id).flatMap(buffer => buffer.editing.cursorPositions.headOption.map(buffer -> _)) match
      case Some((buffer, cursor)) =>
        val surface = state.persisted.config.surfaceConfig
        val viewport =
          if surface.columnModeEnabled && surface.wordWrapEnabled then
            CursorViewport.adjustForCursorColumnMode(buffer, state, cursor, TestMeasure.wrapCache())
          else CursorViewport.adjustForCursor(buffer, state, cursor, TestMeasure.wrapCache())
        val placed = buffer.copy(viewport = viewport)
        state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers.updated(id, placed)))
      case None => state

  private[perf] def inputBenchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val (stateManager, proseBufferId) = proseStateManager()
    def buffer: Option[Buffer] = stateManager.getCurrentState.unsafeRunSync().persisted.buffers.get(proseBufferId)
    def cursor: Option[CursorPosition] = buffer.flatMap(_.editing.cursorPositions.headOption)
    def length: Option[Int]            = buffer.map(_.document.content.weight)
    def roundTrip(there: Event, back: Event): Unit =
      (stateManager.applyEvent(there) >> stateManager.applyEvent(back)).unsafeRunSync()
    def cursorOnScreen: Boolean =
      buffer.zip(cursor).exists((b, c) => c.line >= b.viewport.topLine && b.viewport.visibleLines > 24)
    // A fresh letter each keystroke, so the edited line's text is new every time and never served from a cache.
    val typedLetters = Iterator.continually('a' to 'z').flatten
    BenchmarkRunner.Benchmark.sharing((stateManager, proseBufferId))(
      List(
        BenchmarkRunner.Benchmark(
          "laptop.input.state_manager.move_down_up",
          3,
          20,
          () =>
            val before = cursor
            stateManager.applyEvent(MoveDown).unsafeRunSync()
            val moved = cursor
            stateManager.applyEvent(MoveUp).unsafeRunSync()
            assert(
              moved != before && cursor == before && cursorOnScreen,
              s"cursor did not move down and back on screen: $before -> $moved -> $cursor, viewport ${buffer.map(_.viewport)}"
            )
          ,
          () => roundTrip(MoveDown, MoveUp)
        ),
        BenchmarkRunner.Benchmark(
          "laptop.input.state_manager.type_and_delete",
          3,
          20,
          () =>
            val before = length
            roundTrip(InsertChar('x'), DeleteBackward)
            assert(length == before, s"type-and-delete changed the document length: $before -> $length")
          ,
          () => roundTrip(InsertChar('x'), DeleteBackward)
        ),
        BenchmarkRunner.Benchmark(
          "laptop.input.state_manager.continuous_typing",
          3,
          20,
          () =>
            val before = length
            stateManager.applyEvent(InsertChar(typedLetters.next())).unsafeRunSync()
            assert(
              length == before.map(_ + 1) && cursorOnScreen,
              s"typing did not grow the document: $before -> $length"
            )
          ,
          () => stateManager.applyEvent(InsertChar(typedLetters.next())).unsafeRunSync(),
          fixedSampleCount = true
        ),
        BenchmarkRunner.Benchmark(
          "laptop.input.state_manager.page_down_up",
          3,
          20,
          () =>
            val before = cursor.map(_.line)
            stateManager.applyEvent(PageDown).unsafeRunSync()
            val moved = cursor.map(_.line)
            stateManager.applyEvent(PageUp).unsafeRunSync()
            assert(
              moved.exists(m => before.exists(_ < m)) && cursor.map(_.line) == before && cursorOnScreen,
              s"cursor did not page down and back on screen: $before -> $moved -> $cursor"
            )
          ,
          () => roundTrip(PageDown, PageUp)
        )
      )
    ) ++ typewriterBenchmarks ++ GoToLineBenchmarks.benchmarks ++ FirstPageDownBenchmarks.benchmarks

  /** Typing seeded-random letters, so almost every keystroke edits text the wrap cache has not seen: the cyclic a..z of
    * `continuous_typing` and the re-typed text of `type_and_delete` repeat wraps and flatter the typing path. Paragraph
    * length is the variable between the two, as a paragraph's wrap is redone on every keystroke.
    */
  private[perf] def typingBenchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    List(
      typingBenchmark("laptop.input.state_manager.typing_random_letters", proseStateManager()),
      typingBenchmark(
        "laptop.input.state_manager.typing_long_paragraph",
        stateManagerHolding(
          BenchmarkFixtures.longParagraph(LongParagraphChars),
          cursorColumn = LongParagraphChars / 2
        )
      )
    )

  private val LongParagraphChars = 4_000

  private[perf] def typingBenchmark(name: String, session: => (StateManager, BufferId))(using
    IORuntime
  ): BenchmarkRunner.Benchmark =
    lazy val (stateManager, bufferId) = session
    def buffer: Option[Buffer]        = stateManager.getCurrentState.unsafeRunSync().persisted.buffers.get(bufferId)
    def length: Option[Int]           = buffer.map(_.document.content.weight)
    def cursorOnScreen: Boolean =
      buffer
        .flatMap(b => b.editing.cursorPositions.headOption.map(b -> _))
        .exists((b, c) => c.line >= b.viewport.topLine && b.viewport.visibleLines > 24)
    val letters = BenchmarkFixtures.randomLetters(seed = 42L)
    BenchmarkRunner.Benchmark.building((stateManager, bufferId))(
      BenchmarkRunner.Benchmark(
        name,
        3,
        BenchmarkIterationCounts.RandomTyping,
        () =>
          val before = length
          stateManager.applyEvent(InsertChar(letters.next())).unsafeRunSync()
          assert(length == before.map(_ + 1) && cursorOnScreen, s"typing did not grow the document: $before -> $length")
        ,
        () => stateManager.applyEvent(InsertChar(letters.next())).unsafeRunSync(),
        fixedSampleCount = true
      )
    )

  private def typewriterBenchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    val typewriter =
      ChromeOn.config.copy(surfaceConfig = ChromeOn.config.surfaceConfig.copy(typewriterScrollingEnabled = true))
    lazy val (stateManager, proseBufferId) = proseStateManager(config = typewriter)
    def length: Option[Int] =
      stateManager.getCurrentState.unsafeRunSync().persisted.buffers.get(proseBufferId).map(_.document.content.weight)
    def keystroke(): Unit = (stateManager.applyEvent(InsertChar('x')) >> stateManager.applyEvent(DeleteBackward))
      .unsafeRunSync()
    BenchmarkRunner.Benchmark.sharing((stateManager, proseBufferId))(
      List(
        BenchmarkRunner.Benchmark(
          "laptop.input.state_manager.typewriter_keystroke",
          3,
          20,
          () =>
            val before = length
            keystroke()
            assert(length == before, s"typewriter keystroke changed the document length: $before -> $length")
          ,
          () => keystroke()
        )
      )
    )

  private val uiFont    = TestFontSpecs.logical("SansSerif", codeFont.sizePt)
  private val uiMetrics = TestMeasure.cellMetrics(uiFont)

  /** A window's frame loop over one persisting image of `backend`: one screen, and every frame told what the transition
    * into it damaged, as `AppRuntime` reports it, so only damaged rows are redrawn and the rest of the image is kept.
    * Like the app's base frames it leaves the caret out; the window fills carets over the presented frame.
    */
  final private[perf] class PersistingFrames(
      codeFont: FontSpec = LaptopFrameBenchmarks.codeFont,
      textFont: FontSpec = LaptopFrameBenchmarks.textFont,
      cellMetrics: CellMetrics = LaptopFrameBenchmarks.cellMetrics,
      viewport: ViewportSize = LaptopFrameBenchmarks.viewport,
      backend: FrameBackend = SkiaFrames,
      // A session's own caches, so frames find the lines its state manager wrapped ahead, as the app's frames do.
      caches: RenderCaches = TestMeasure.renderCaches()
  ):
    private val frame =
      backend.newFrame(math.ceil(LogicalWidthPx * DeviceScale).toInt, math.ceil(LogicalHeightPx * DeviceScale).toInt)
    private val screen = ScreenIdentity(this)
    private val output = AtomicReference(FrameOutput(screen, new AtomicReference(None)))

    /** What the planner drew and kept for the latest frame. */
    def lastPlan: Option[FramePlan] = output.get.lastPlan.get

    /** What the latest frame counted, once [[counting]] has switched the counters on. */
    def lastFrame: FrameCounts = caches.frameCounters.lastFrame

    /** Counts only the frames drawn in `work`, so the timed frames carry no counting at all. */
    def counting[A](work: => A): A =
      caches.frameCounters.setEnabled(true)
      try work
      finally caches.frameCounters.setEnabled(false)

    def render(state: AppState, damage: Damage): FramePixels =
      val surface = backend.surfaceOver(
        frame,
        cellMetrics,
        codeFont,
        LogicalWidthPx,
        LogicalHeightPx,
        DeviceScale,
        persists = true,
        caches,
        Some(screen)
      )
      val _ = RendererFramePlanner.renderFrame(
        state,
        cursorVisible = false,
        surface,
        viewport,
        caches.authoritativeScene.forState(state, viewport, codeFont, textFont),
        codeFont,
        textFont,
        uiFont,
        cellMetrics,
        uiMetrics,
        None,
        Some(output.updateAndGet(_ => FrameOutput(screen, new AtomicReference(None)))),
        damage,
        caches = caches
      )
      frame

  /** One step of a transition and back again, each frame carrying the damage `damageOf` reports for its step --
    * computed once up front, so the benchmark times the frame alone. `damageOf` is `DamageProducer.forTransition`
    * except where a spec shows that [[verify]] catches damage that is wrong.
    */
  final private[perf] class AlternatingTransition(
      backend: FrameBackend,
      before: AppState,
      after: AppState,
      damageOf: (AppState, AppState) => Damage = DamageProducer.forTransition
  ):
    private val frames   = PersistingFrames(backend = backend)
    private val forward  = damageOf(before, after)
    private val backward = damageOf(after, before)
    private val steps    = Iterator.continually(List(after -> forward, before -> backward)).flatten
    val _                = frames.render(before, Damage.Everything)

    def forwardDamage: Damage = forward

    def nextFrame(): FramePixels = drawNext()._2

    /** The next frame with the state it shows. A check pairs each frame with this state rather than with its position,
      * so it holds after any number of timed frames, odd or even.
      */
    def drawNext(): (AppState, FramePixels) =
      val (state, damage) = steps.next()
      state -> frames.render(state, damage)

    /** Both damaged frames must match a frame drawn from scratch for the same state, pixel for pixel: a line number
      * repaints only with its own row (#1839), so no ink of it is left over a row that was kept. They must also redraw
      * no more than `maxRowsDrawn` rows, so damage that widens, or a row reuse that stops reusing, fails here rather
      * than showing up only as milliseconds.
      */
    def verify(name: String, maxRowsDrawn: Long): Unit =
      List.fill(2)(()).foreach { _ =>
        val ((expected, drawn), counts) = frames.counting((drawNext(), frames.lastFrame))
        val diff =
          differingPixels(
            drawn,
            LaptopColdFrames.of(backend, expected, TestMeasure.renderCaches(), cursorVisible = false)
          )
        assert(
          diff.isEmpty,
          s"$name: the damaged frame differs from a full frame in ${diff.size} pixels: ${diff.take(8).mkString(" ")}"
        )
        assert(
          counts(FrameCounter.RowsDrawn) <= maxRowsDrawn,
          s"$name: the damaged frame redrew ${counts(FrameCounter.RowsDrawn)} rows of " +
            s"${counts(FrameCounter.RowsDrawn) + counts(FrameCounter.RowsPreserved)}, more than the $maxRowsDrawn allowed"
        )
      }

  /** An [[AlternatingTransition]] on Skia's CPU raster, which the scaling rows draw their frames with. */
  private[perf] def rasterTransition(before: AppState, after: AppState): AlternatingTransition =
    AlternatingTransition(SkiaFrames, before, after)

  /** A frame of `state` drawn from scratch on Skia's CPU raster, without the caret. */
  private[perf] def rasterColdFrame(state: AppState): FramePixels =
    LaptopColdFrames.of(SkiaFrames, state, TestMeasure.renderCaches(), cursorVisible = false)

  /** The device pixels where `a` and `b` differ, as `(x, y)`. */
  private[perf] def differingPixels(a: FramePixels, b: FramePixels): IndexedSeq[(Int, Int)] =
    val width   = a.widthPx
    val pixelsA = a.rgbPixels
    val pixelsB = b.rgbPixels
    pixelsA.indices.filter(index => pixelsA(index) != pixelsB(index)).map(index => (index % width, index / width))

  /** Typing and wheel-scrolling as a session at this size meets them. The states come from a live `StateManager` (see
    * [[proseStateManager]]), so the damage is what the app itself reports for the step. Typing alternates one inserted
    * letter with its removal, so the edited row's wrapped layout is served from cache, unlike a real new keystroke.
    */
  final private[perf] case class InteractionTransitions(
      beforeTyping: AppState,
      afterTyping: AppState,
      afterScroll: AppState
  )

  private def interactionTransitions(using IORuntime, StateManagerOwner): InteractionTransitions =
    val (stateManager, _)           = proseStateManager()
    val (beforeTyping, afterTyping) = TypingTransition.of(stateManager)
    stateManager.applyEvent(ScrollDown(3)).unsafeRunSync()
    InteractionTransitions(beforeTyping, afterTyping, stateManager.getCurrentState.unsafeRunSync())

  private def typingFrameRow(name: String, transition: => AlternatingTransition): BenchmarkRunner.Benchmark =
    lazy val typing = transition
    BenchmarkRunner.Benchmark.building(typing)(
      BenchmarkRunner.Benchmark(
        name,
        2,
        12,
        () =>
          assert(typing.forwardDamage != Damage.Everything, "typing damaged the whole frame")
          typing.verify("typing", MaxTypingRowsDrawn)
        ,
        () => typing.nextFrame()
      )
    )

  private def scrollFrameRow(name: String, transition: => AlternatingTransition): BenchmarkRunner.Benchmark =
    lazy val scroll = transition
    BenchmarkRunner.Benchmark.building(scroll)(
      BenchmarkRunner.Benchmark(
        name,
        2,
        12,
        () =>
          assert(scroll.forwardDamage != Damage.Everything, "scrolling damaged the whole frame")
          scroll.verify("scroll", MaxScrollRowsDrawn)
        ,
        () => scroll.nextFrame()
      )
    )

  /** A typing frame and a scroll frame on Skia's CPU raster surface, with the same states, the same damage and the same
    * check before timing (the row caps and pixel equality with a frame drawn from scratch, here by Skia). They are
    * named under `skia.`, which `scripts/perf-gate-excluded-rows.txt` keeps off the per-PR gate: Skia is the default
    * renderer, and the nightly ABBA judges these rows.
    */
  private[perf] def skiaInteractionBenchmarks(
    transitions: => InteractionTransitions,
    backend: FrameBackend = SkiaFrames
  ): List[BenchmarkRunner.Benchmark] =
    lazy val built = transitions
    List(
      typingFrameRow(
        "skia.laptop.render.typing_frame_2x",
        AlternatingTransition(backend, built.beforeTyping, built.afterTyping)
      ),
      scrollFrameRow(
        "skia.laptop.render.scroll_frame_2x",
        AlternatingTransition(backend, built.afterTyping, built.afterScroll)
      )
    )

  /** The typing frame in floating chrome, kept out of [[interactionBenchmarks]], whose rows are pinned. */
  private[perf] def floatingTypingBenchmarks()(using StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    List(FloatingTypingFrames.benchmark(SkiaFrames))

  private[perf] def interactionBenchmarks(transitions: => InteractionTransitions): List[BenchmarkRunner.Benchmark] =
    lazy val built = transitions
    List(
      BenchmarkRunner.Benchmark.building(built)(
        BenchmarkRunner.Benchmark(
          "laptop.damage.typing_transition",
          3,
          20,
          () =>
            assert(
              DamageProducer.forTransition(built.beforeTyping, built.afterTyping) != Damage.Nothing,
              "typing damaged nothing"
            ),
          () => DamageProducer.forTransition(built.beforeTyping, built.afterTyping)
        )
      )
    )
