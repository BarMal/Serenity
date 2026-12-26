package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.diagnostics.FrameCounter
import com.serenity.keystroke.events.PageDown
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, StateManager}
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
      )
    )

  private[perf] def fixture()(using IORuntime): Fixture =
    val ahead                  = ObservedWrapAhead()
    val (stateManager, buffer) = LaptopFrameBenchmarks.proseStateManager(cursorLine = CaretLine, wrapAhead = ahead.into)
    val frames                 = LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches)
    val before                 = currentState(stateManager)
    val _                      = frames.render(before, Damage.Everything)
    ahead.awaitLatest.unsafeRunSync()
    stateManager.applyEvent(PageDown).unsafeRunSync()
    val after = currentState(stateManager)
    Fixture(frames, before, after, DamageProducer.forTransition(before, after), buffer)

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
