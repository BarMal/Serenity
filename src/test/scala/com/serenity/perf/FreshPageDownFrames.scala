package com.serenity.perf

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.app.NextPageText
import com.serenity.diagnostics.FrameCounter
import com.serenity.keystroke.events.{MoveRight, PageDown}
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, RenderCaches, SceneAhead, ScenePrefetch, StateManager, WrapAhead}
import com.serenity.state.models.{AppState, BufferId, Damage, Viewport}
import com.serenity.testkit.{StateManagerOwner, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, FramePlan}

/** A PageDown frame onto a page this session has not drawn. Every call gets a prose session that has drawn its first
  * page with its own render caches and wrapped the next page ahead, as an editor left open for a moment does, and times
  * drawing the page PageDown lands on with the damage paging makes. The `panes.split*.page_down_frame` rows alternate
  * two pages, so after their first pair both are laid out and drawn from caches, which a real PageDown never is.
  */
private[perf] object FreshPageDownFrames:

  private given Balance = Balance.default

  private val CaretLine  = 100
  private val Warmups    = 5
  private val Iterations = 12

  /** Most of a laptop page of prose: a frame onto a new page that drew fewer rows reused rows it had never shown. */
  private val MinRowsDrawn = 30L

  final class Fixture(
      frames: LaptopFrameBenchmarks.PersistingFrames,
      before: AppState,
      val after: AppState,
      damage: Damage,
      bufferId: BufferId,
      session: Session
  ):
    def draw(): FramePixels = frames.render(after, damage)

    def lastPlan: Option[FramePlan] = frames.lastPlan

    def drawCountingRows(): (FramePixels, Long) =
      // Read inside the counting window: closing it resets the counts.
      frames.counting(draw() -> frames.lastFrame.values.getOrElse(FrameCounter.RowsDrawn, 0L))

    def fromScratch: FramePixels = session.frames(TestMeasure.renderCaches()).render(after, Damage.Everything)

    def viewportBefore: Viewport = viewportIn(before)
    def viewportAfter: Viewport  = viewportIn(after)

    private def viewportIn(state: AppState): Viewport =
      state.persisted.buffers.get(bufferId).map(_.viewport).getOrElse(sys.error(s"no buffer $bufferId"))

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    List(
      BenchmarkRunner.Benchmark.fresh("skia.laptop.render.page_down_fresh_2x", Warmups, Iterations)(
        fixture(presents = true)
      )(
        verify = verify,
        run = _.draw()
      ),
      // The same frame with the app's scene prefetch on: the gap between the two rows is what laying the next page's
      // scene out ahead saves, and the row above keeps the cold path (a resize, a jump) from regressing unseen.
      BenchmarkRunner.Benchmark.fresh("skia.laptop.render.page_down_prefetched_2x", Warmups, Iterations)(
        fixture(prefetched = true, presents = true)
      )(verify = verify, run = _.draw()),
      // A ligature font shapes every row it draws, where the logical fonts above shape none of this prose: the gap
      // between these two rows is what shaping the next page's text ahead saves.
      BenchmarkRunner.Benchmark.fresh("skia.laptop.render.page_down_ligature_prefetched_2x", Warmups, Iterations)(
        fixture(prefetched = true, session = Session.ligature, presents = true)
      )(verify = verify, run = _.draw()),
      BenchmarkRunner.Benchmark.fresh("skia.laptop.render.page_down_ligature_warmed_2x", Warmups, Iterations)(
        fixture(prefetched = true, session = Session.ligature, warmer = NextPageText.warmer, presents = true)
      )(verify = verify, run = _.draw())
    )

  /** The fonts a session draws in, and the window in the cells those fonts make of it. */
  final private[perf] case class Session(code: FontSpec, text: FontSpec, metrics: CellMetrics, grid: ViewportSize):
    def frames(caches: RenderCaches, presents: Boolean = false): LaptopFrameBenchmarks.PersistingFrames =
      LaptopFrameBenchmarks.PersistingFrames(code, text, metrics, grid, caches = caches, presents = presents)

  private[perf] object Session:

    val logical: Session = Session(
      LaptopFrameBenchmarks.codeFont,
      LaptopFrameBenchmarks.textFont,
      LaptopFrameBenchmarks.cellMetrics,
      LaptopFrameBenchmarks.viewport
    )

    /** The bundled code font as the app loads it, ligatures on. */
    def ligature(using IORuntime): Session =
      val font = FontLoader.loadCodeSpec(FontConfig(fontSize = LaptopFrameBenchmarks.codeFont.sizePt)).unsafeRunSync()
      val metrics = TestMeasure.cellMetrics(font)
      val grid = ViewportSize(
        LaptopFrameBenchmarks.LogicalWidthPx / metrics.charWidth,
        LaptopFrameBenchmarks.LogicalHeightPx / metrics.lineHeight
      )
      Session(font, font, metrics, grid)

  /** With `prefetched`, the session runs the app's scene prefetch, and the caret steps once after the first frame, as
    * the last thing a user did before pausing: a prefetch follows a commit, for the inputs the latest frame drew with.
    */
  private[perf] def fixture(
    prefetched: Boolean = false,
    session: Session = Session.logical,
    warmer: RenderCaches => SceneAhead.Warmer = _ => SceneAhead.leaveAsLaidOut,
    // The rows present their frames as the app does; the specs read the planner's plan, which only the plain path keeps.
    presents: Boolean = false
  )(using IORuntime, StateManagerOwner): Fixture =
    val ahead    = ObservedWrapAhead()
    val prepared = new LinkedBlockingQueue[AppState]()
    val warmed   = new LinkedBlockingQueue[SceneAhead]()
    val (stateManager, buffer) = LaptopFrameBenchmarks.proseStateManager(
      cursorLine = CaretLine,
      grid = session.grid,
      wrapAhead = ahead.into,
      scenePrefetch =
        if prefetched then
          caches =>
            val warm = warmer(caches)
            ScenePrefetch.observed(
              caches.wrappedLines,
              caches.authoritativeScene,
              prepared.put,
              (page, current) =>
                warm(page, current)
                warmed.put(page)
            )
        else _ => WrapAhead.none
    )
    val frames = session.frames(stateManager.renderCaches, presents)
    val first  = currentState(stateManager)
    val _      = frames.render(first, Damage.Everything)
    val before =
      if !prefetched then first
      else
        warmed.clear()
        stateManager.applyEvent(MoveRight).unsafeRunSync()
        val stepped = currentState(stateManager)
        val _       = frames.render(stepped, DamageProducer.forTransition(first, stepped))
        awaitPrepared(prepared, stepped)
        if Option(warmed.poll(10, TimeUnit.SECONDS)).isEmpty then sys.error("the next page was never warmed")
        stepped
    ahead.awaitLatest.unsafeRunSync()
    stateManager.applyEvent(PageDown).unsafeRunSync()
    val after = currentState(stateManager)
    Fixture(frames, before, after, DamageProducer.forTransition(before, after), buffer, session)

  @annotation.tailrec
  private def awaitPrepared(prepared: LinkedBlockingQueue[AppState], state: AppState): Unit =
    Option(prepared.poll(10, TimeUnit.SECONDS)) match
      case Some(done) if done eq state => ()
      case Some(_)                     => awaitPrepared(prepared, state)
      case None                        => sys.error("the scene prefetch never laid out the next page")

  private def currentState(stateManager: StateManager)(using IORuntime): AppState =
    stateManager.getCurrentState.unsafeRunSync()

  private def verify(fixture: Fixture): Unit =
    val (drawn, rows) = fixture.drawCountingRows()
    assert(rows >= MinRowsDrawn, s"the PageDown frame drew $rows rows, fewer than the $MinRowsDrawn of a new page")
    val differing = LaptopFrameBenchmarks.differingPixels(drawn, fixture.fromScratch)
    assert(
      differing.isEmpty,
      s"the PageDown frame differs from a frame drawn from scratch in ${differing.size} pixels: " +
        differing.take(8).mkString(" ")
    )
