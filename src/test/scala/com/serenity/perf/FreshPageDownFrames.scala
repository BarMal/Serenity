package com.serenity.perf

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.diagnostics.FrameCounter
import com.serenity.keystroke.events.{MoveRight, PageDown}
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, ScenePrefetch, StateManager, WrapAhead}
import com.serenity.state.models.{AppState, BufferId, Damage, Viewport}
import com.serenity.ui.renderer.FramePlan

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
      bufferId: BufferId
  ):
    def draw(): FramePixels = frames.render(after, damage)

    def lastPlan: Option[FramePlan] = frames.lastPlan

    def drawCountingRows(): (FramePixels, Long) =
      // Read inside the counting window: closing it resets the counts.
      frames.counting(draw() -> frames.lastFrame.values.getOrElse(FrameCounter.RowsDrawn, 0L))

    def viewportBefore: Viewport = viewportIn(before)
    def viewportAfter: Viewport  = viewportIn(after)

    private def viewportIn(state: AppState): Viewport =
      state.persisted.buffers.get(bufferId).map(_.viewport).getOrElse(sys.error(s"no buffer $bufferId"))

  def benchmarks(using IORuntime): List[BenchmarkRunner.Benchmark] =
    List(
      BenchmarkRunner.Benchmark.fresh("skia.laptop.render.page_down_fresh_2x", Warmups, Iterations)(fixture())(
        verify = verify,
        run = _.draw()
      ),
      // The same frame with the app's scene prefetch on: the gap between the two rows is what laying the next page's
      // scene out ahead saves, and the row above keeps the cold path (a resize, a jump) from regressing unseen.
      BenchmarkRunner.Benchmark.fresh("skia.laptop.render.page_down_prefetched_2x", Warmups, Iterations)(
        fixture(prefetched = true)
      )(verify = verify, run = _.draw())
    )

  /** With `prefetched`, the session runs the app's scene prefetch, and the caret steps once after the first frame, as
    * the last thing a user did before pausing: a prefetch follows a commit, for the inputs the latest frame drew with.
    */
  private[perf] def fixture(prefetched: Boolean = false)(using IORuntime): Fixture =
    val ahead    = ObservedWrapAhead()
    val prepared = new LinkedBlockingQueue[AppState]()
    val (stateManager, buffer) = LaptopFrameBenchmarks.proseStateManager(
      cursorLine = CaretLine,
      wrapAhead = ahead.into,
      scenePrefetch =
        if prefetched then
          caches => ScenePrefetch.observed(caches.wrappedLines, caches.authoritativeScene, prepared.put)
        else _ => WrapAhead.none
    )
    val frames = LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches)
    val first  = currentState(stateManager)
    val _      = frames.render(first, Damage.Everything)
    val before =
      if !prefetched then first
      else
        stateManager.applyEvent(MoveRight).unsafeRunSync()
        val stepped = currentState(stateManager)
        val _       = frames.render(stepped, DamageProducer.forTransition(first, stepped))
        awaitPrepared(prepared, stepped)
        stepped
    ahead.awaitLatest.unsafeRunSync()
    stateManager.applyEvent(PageDown).unsafeRunSync()
    val after = currentState(stateManager)
    Fixture(frames, before, after, DamageProducer.forTransition(before, after), buffer)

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
    val differing = LaptopFrameBenchmarks.differingPixels(drawn, LaptopFrameBenchmarks.rasterColdFrame(fixture.after))
    assert(
      differing.isEmpty,
      s"the PageDown frame differs from a frame drawn from scratch in ${differing.size} pixels: " +
        differing.take(8).mkString(" ")
    )
