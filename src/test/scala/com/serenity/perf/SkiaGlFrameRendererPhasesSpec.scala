package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import cats.effect.unsafe.implicits.global
import com.serenity.diagnostics.{FramePhase, FramePhaseClock}
import com.serenity.state.models.Damage
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The SDL3 benchmarks' renderer feeds its owner's frame-phase clock the way the app's own frame does (#2380), so the
  * key-latency trace can split `render` into layout, draw and flush on the SDL3 path as it does under Swing.
  */
class SkiaGlFrameRendererPhasesSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private val metrics = TestMeasure.cellMetrics(LaptopFrameBenchmarks.codeFont)
  private val grid    = LaptopFrameBenchmarks.viewport

  "The GL frame benchmarks' renderer" should "clock the scene as layout and the frame as draw, with the flush inside it" in {
    val caches  = TestMeasure.renderCaches()
    val atFlush = new AtomicReference(Option.empty[FramePhaseClock.Snapshot])
    val surface = new NullRenderSurface(
      LaptopFrameBenchmarks.LogicalWidthPx,
      LaptopFrameBenchmarks.LogicalHeightPx,
      LaptopFrameBenchmarks.DeviceScale,
      onFlush = () => atFlush.set(Some(caches.framePhases.snapshot))
    )
    val renderer = SkiaGlFrameBenchmarks.Renderer(metrics, grid, draw => draw(surface), caches)
    val state    = LaptopFrameBenchmarks.proseStateManager(grid = grid)._1.getCurrentState.unsafeRunSync()
    val before   = caches.framePhases.snapshot

    renderer.render(state, Damage.Everything)

    val after = caches.framePhases.snapshot
    val split = FramePhaseClock.split(before, after)
    split(FramePhase.RenderLayout) should be > 0L
    split(FramePhase.RenderDraw) should be > 0L
    (after.drawNanos - before.drawNanos) should be >= (after.flushNanos - before.flushNanos)
    // The scene is built before anything is drawn: at the flush, layout has been clocked and the draw has not ended.
    val seenAtFlush = atFlush.get.getOrElse(fail("the frame was never flushed"))
    seenAtFlush.layoutNanos shouldBe after.layoutNanos
    seenAtFlush.drawNanos shouldBe before.drawNanos
  }
