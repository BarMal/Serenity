package com.serenity.diagnostics

import java.util.concurrent.atomic.AtomicLong

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FrameTimingsSpec extends AnyFlatSpec with Matchers:

  private val Ms = 1_000_000L

  /** A clock the test advances by hand, in nanoseconds. */
  final private class ManualClock(start: Long = 0L):
    private val now                 = new AtomicLong(start)
    def advanceMs(ms: Double): Unit = now.addAndGet((ms * Ms).toLong): Unit
    def read(): Long                = now.get()

  private def recorder(): (FrameTimings, ManualClock) =
    val clock   = ManualClock()
    val timings = FrameTimings(() => clock.read())
    timings.setEnabled(true)
    (timings, clock)

  "FrameTimings" should "attribute one keystroke's journey to each phase it passes through" in {
    val (timings, clock) = recorder()

    timings.inputArrived()
    clock.advanceMs(1)
    timings.inputApplyStarted()
    clock.advanceMs(2)
    timings.inputApplyFinished()
    clock.advanceMs(3)
    timings.renderStarted()
    clock.advanceMs(4)
    timings.framePublished()
    timings.renderFinished(FrameKind.Full)
    clock.advanceMs(5)
    val paintStart = timings.paintStarted()
    clock.advanceMs(6)
    timings.paintFinished(paintStart)

    val summary = timings.drain()
    summary.phases(FramePhase.InputQueue).p50Ms shouldBe 1.0
    summary.phases(FramePhase.InputApply).p50Ms shouldBe 2.0
    summary.phases(FramePhase.RenderWait).p50Ms shouldBe 3.0
    summary.phases(FramePhase.Render).p50Ms shouldBe 4.0
    summary.phases(FramePhase.PaintWait).p50Ms shouldBe 5.0
    summary.phases(FramePhase.Paint).p50Ms shouldBe 6.0
    summary.phases(FramePhase.InputToPaint).p50Ms shouldBe 21.0
    summary.frames shouldBe Map(FrameKind.Full -> 1)
  }

  it should "measure input-to-paint from the earliest input a painted frame reflects" in {
    val (timings, clock) = recorder()

    timings.inputArrived()
    clock.advanceMs(5)
    timings.inputArrived()
    timings.inputApplyStarted()
    timings.inputApplyFinished()
    timings.renderStarted()
    timings.framePublished()
    timings.renderFinished(FrameKind.Full)
    timings.paintFinished(timings.paintStarted())

    timings.drain().phases(FramePhase.InputToPaint).p50Ms shouldBe 5.0
  }

  it should "not charge input latency to a paint whose frame was drawn before the input was applied" in {
    val (timings, clock) = recorder()

    timings.renderStarted()
    timings.framePublished()
    timings.renderFinished(FrameKind.Full)
    timings.inputArrived()
    clock.advanceMs(2)
    timings.paintFinished(timings.paintStarted())

    timings.drain().phases.get(FramePhase.InputToPaint) shouldBe None
  }

  it should "time a paint Swing requested on its own without inventing a paint wait" in {
    val (timings, clock) = recorder()

    val start = timings.paintStarted()
    clock.advanceMs(3)
    timings.paintFinished(start)

    val summary = timings.drain()
    summary.phases(FramePhase.Paint).p50Ms shouldBe 3.0
    summary.phases.get(FramePhase.PaintWait) shouldBe None
  }

  it should "count the paints each source stamped, and put the counts in the log line" in {
    val (timings, _) = recorder()

    timings.paintFinished(timings.paintStarted(), PaintSource.Canvas)
    timings.paintFinished(timings.paintStarted(), PaintSource.Canvas)
    timings.paintFinished(timings.paintStarted(), PaintSource.Layer)

    val summary = timings.drain()
    summary.paints shouldBe Map(PaintSource.Canvas -> 2, PaintSource.Layer -> 1)
    summary.logLine should include("paints canvas=2 layer=1")
    timings.drain().paints shouldBe empty
  }

  it should "not take a canvas paint under a layer for the paint that shows a frame" in {
    val (timings, clock) = recorder()

    timings.inputArrived()
    timings.inputApplyStarted()
    timings.inputApplyFinished()
    timings.renderStarted()
    timings.framePublished()
    timings.renderFinished(FrameKind.Full)
    clock.advanceMs(2)
    val under = timings.paintStarted(PaintSource.CanvasUnderLayer)
    clock.advanceMs(1)
    timings.paintFinished(under, PaintSource.CanvasUnderLayer)
    clock.advanceMs(3)
    val drawn = timings.paintStarted(PaintSource.Layer)
    clock.advanceMs(4)
    timings.paintFinished(drawn, PaintSource.Layer)

    val summary = timings.drain()
    summary.phases(FramePhase.Paint).count shouldBe 1
    summary.phases(FramePhase.Paint).p50Ms shouldBe 4.0
    summary.phases(FramePhase.PaintWait).p50Ms shouldBe 6.0
    summary.phases(FramePhase.InputToPaint).p50Ms shouldBe 10.0
    summary.paints shouldBe Map(PaintSource.CanvasUnderLayer -> 1, PaintSource.Layer -> 1)
    summary.logLine should include("paints layer=1 canvas-under-layer=1")
  }

  it should "stamp a canvas paint as the canvas's own, or as one under the layer while a layer is attached" in {
    val (timings, _) = recorder()

    timings.canvasPaintStarted(layerAttached = false).finished()
    timings.canvasPaintStarted(layerAttached = true).finished()

    timings.drain().paints shouldBe Map(PaintSource.Canvas -> 1, PaintSource.CanvasUnderLayer -> 1)
  }

  it should "leave the paint counts out of the log line when nothing painted" in {
    val (timings, _) = recorder()

    timings.drain().logLine should not include "paints"
  }

  it should "time a block of work against a phase" in {
    val (timings, clock) = recorder()

    val result = timings.timed(FramePhase.Sync) { clock.advanceMs(7); "done" }

    result shouldBe "done"
    timings.drain().phases(FramePhase.Sync).maxMs shouldBe 7.0
  }

  it should "time an IO against a phase, even when it fails" in {
    import cats.effect.IO
    import cats.effect.unsafe.implicits.global
    val (timings, clock) = recorder()

    val outcome = timings.timedIO(FramePhase.Sync)(IO(clock.advanceMs(4)) >> IO.raiseError(new RuntimeException("x")))

    outcome.attempt.unsafeRunSync().isLeft shouldBe true
    timings.drain().phases(FramePhase.Sync).maxMs shouldBe 4.0
  }

  it should "start a fresh window after each drain, keeping in-flight input" in {
    val (timings, clock) = recorder()
    timings.renderStarted()
    timings.framePublished()
    timings.renderFinished(FrameKind.CursorOnly)
    timings.inputArrived()
    clock.advanceMs(5_000)

    val first = timings.drain()
    first.elapsedMs shouldBe 5_000.0
    first.frames shouldBe Map(FrameKind.CursorOnly -> 1)

    clock.advanceMs(1)
    timings.inputApplyStarted()
    val second = timings.drain()
    second.frames shouldBe empty
    second.phases(FramePhase.InputQueue).p50Ms shouldBe 5_001.0
  }

  "FrameTimingState" should "keep only the most recent samples per phase" in {
    val filled = (1 to FrameTimingState.MaxSamplesPerPhase + 10).foldLeft(FrameTimingState.start(0L)) { (state, i) =>
      state.record(FramePhase.Paint, i.toLong * Ms)
    }

    val stats = filled.summary(now = 0L).phases(FramePhase.Paint)
    stats.count shouldBe FrameTimingState.MaxSamplesPerPhase
    stats.maxMs shouldBe (FrameTimingState.MaxSamplesPerPhase + 10).toDouble
  }

  "PhaseStats" should "report nearest-rank percentiles" in {
    val stats = PhaseStats.of((1 to 100).map(_.toLong * Ms).toVector)

    stats.count shouldBe 100
    stats.p50Ms shouldBe 50.0
    stats.p95Ms shouldBe 95.0
    stats.maxMs shouldBe 100.0
  }

  "FrameTimingSummary.logLine" should "report frame rates and every phase that saw samples, in pipeline order" in {
    val (timings, clock) = recorder()
    timings.renderStarted()
    clock.advanceMs(2.5)
    timings.framePublished()
    timings.renderFinished(FrameKind.Full)
    timings.timed(FramePhase.Render)(clock.advanceMs(2.5))
    clock.advanceMs(4_995)

    timings.drain().logLine shouldBe
      "[FRAME] window=5.0s full=1 (0.2/s) cursor=0 (0.0/s) | render p50=2.50 p95=2.50 max=2.50 n=2 ms"
  }

  it should "say so when a window saw no frames at all" in {
    val (timings, clock) = recorder()
    clock.advanceMs(5_000)

    timings.drain().logLine shouldBe "[FRAME] window=5.0s full=0 (0.0/s) cursor=0 (0.0/s) | no samples"
  }

  it should "record nothing while frame timing is off, however many frames pass" in {
    val clock   = ManualClock()
    val timings = FrameTimings(() => clock.read())

    (1 to 10_000).foreach { _ =>
      timings.inputArrived()
      timings.inputApplyStarted()
      timings.inputApplyFinished()
      timings.renderStarted()
      timings.framePublished()
      timings.renderFinished(FrameKind.Full)
      timings.paintFinished(timings.paintStarted())
      timings.timed(FramePhase.Sync)(())
      clock.advanceMs(1)
    }

    val summary = timings.drain()
    timings.isEnabled shouldBe false
    summary.phases shouldBe empty
    summary.frames shouldBe empty
  }

  it should "start recording when enabled and stop again when disabled, discarding what was half-recorded" in {
    val (timings, clock) = recorder()
    timings.setEnabled(false)
    timings.renderStarted()
    timings.setEnabled(true)
    clock.advanceMs(4)
    timings.renderFinished(FrameKind.Full)

    timings.drain().phases shouldBe empty

    timings.renderStarted()
    clock.advanceMs(4)
    timings.renderFinished(FrameKind.Full)
    timings.drain().phases(FramePhase.Render).p50Ms shouldBe 4.0

    timings.setEnabled(false)
    timings.renderStarted()
    timings.renderFinished(FrameKind.Full)
    timings.drain().frames shouldBe empty
  }

  "FrameTimingSummary.logLine" should "report the event-thread lag after the phases, when it has samples" in {
    val timings = FrameTimings()
    timings.setEnabled(true)
    timings.renderStarted()
    timings.framePublished()
    timings.renderFinished(FrameKind.Full)
    val summary = timings.drain()

    summary.withEdtLag(PhaseStats(40, 0.5, 38.0, 61.0)).logLine should
      include(" | edt-lag p50=0.50 p95=38.00 max=61.00 n=40 ms")
    summary.withEdtLag(PhaseStats(0, 0.0, 0.0, 0.0)).logLine should not include "edt-lag"
    summary.logLine should not include "edt-lag"
  }

  "FrameTimingSummary.logLine" should "name the backend and where it counts a frame as presented, once the backend is known" in {
    val skia = FrameTimings(() => 0L, backend = "skia")
    skia.drain().logLine should startWith("[FRAME] backend=skia presented=draw-cycle-end window=")

    val java2d = FrameTimings(() => 0L, backend = "java2d")
    java2d.drain().logLine should startWith("[FRAME] backend=java2d presented=paint-end window=")

    val raster = FrameTimings(() => 0L, backend = "skia-raster")
    raster.drain().logLine should startWith("[FRAME] backend=skia-raster presented=paint-end window=")
  }

  it should "say nothing about a backend that was never named" in {
    FrameTimings(() => 0L).drain().logLine should startWith("[FRAME] window=")
  }

  "PresentPoint.of" should "call the end of Skiko's draw cycle (our callback, the replay on the GPU canvas, the flush and the swap) the presentation of the Skia layer, and the end of a canvas paint everything else" in {
    PresentPoint.of("skia") shouldBe "draw-cycle-end"
    PresentPoint.of("skia-raster") shouldBe "paint-end"
    PresentPoint.of("java2d") shouldBe "paint-end"
  }

  it should "keep the time recorded for a stage of the frame and name it in the log line" in {
    val (timings, _) = recorder()

    timings.recordPhase(FramePhase.RenderDraw, 4 * Ms)
    timings.recordPhase(FramePhase.RenderDraw, 6 * Ms)
    timings.recordPhase(FramePhase.ApplyDamage, 1 * Ms)

    val summary = timings.drain()
    summary.phases(FramePhase.RenderDraw).count shouldBe 2
    summary.phases(FramePhase.RenderDraw).maxMs shouldBe 6.0
    summary.phases(FramePhase.ApplyDamage).p50Ms shouldBe 1.0
    summary.logLine should (include("render-draw p50=") and include("apply-damage p50="))
  }

  it should "record nothing for a stage while timing is off" in {
    val timings = FrameTimings()

    timings.recordPhase(FramePhase.RenderFlush, 4 * Ms)
    timings.setEnabled(true)

    timings.drain().phases.get(FramePhase.RenderFlush) shouldBe None
  }

  it should "hand the time of an apply stage to the latency trace even while frame timing is off" in {
    val clock   = ManualClock()
    val timings = FrameTimings(() => clock.read())
    timings.keyLatency.setEnabled(true)
    timings.keyLatency.keyReceived(System.currentTimeMillis())
    timings.keyLatency.keyEnqueued()
    timings.keyLatency.keysDequeued(1)
    timings.keyLatency.dispatchStarted()

    timings.timed(FramePhase.ApplyDecode)(clock.advanceMs(3))
    timings.keyLatency.keysApplied(1)
    timings.keyLatency.damageEmitted()
    timings.keyLatency.frameWoke()
    timings.keyLatency.frameModelRead()
    timings.keyLatency.framePublished()
    timings.keyLatency.frameEnded()
    timings.keyLatency.paintStarted()
    timings.keyLatency.paintFinished()

    timings.keyLatency.drain().keys.map(_.splits) shouldBe Vector(Map(LatencySplit.ApplyDecode -> 3 * Ms))
    timings.drain().phases shouldBe empty
  }

  it should "time a cursor-only frame apart from the full frames its render's split belongs to (#2794)" in {
    // `render-layout`, `render-draw` and `render-flush` are sampled once per full frame; a cursor-only frame draws
    // none of them. Were its render a `render` sample, the many cheap caret frames would sit under `render`'s
    // percentiles and push them below the full frames' own `render-draw`.
    val (timings, clock) = recorder()
    def frame(kind: FrameKind, ms: Double): Unit =
      timings.renderStarted()
      clock.advanceMs(ms)
      timings.framePublished()
      timings.renderFinished(kind)
    frame(FrameKind.Full, 20)
    timings.recordPhase(FramePhase.RenderDraw, 18 * Ms)
    (1 to 9).foreach(_ => frame(FrameKind.CursorOnly, 1))

    val summary = timings.drain()
    summary.phases(FramePhase.Render).count shouldBe 1
    summary.phases(FramePhase.Render).p95Ms shouldBe 20.0
    summary.phases(FramePhase.RenderCursor).count shouldBe 9
    summary.phases(FramePhase.Render).p95Ms should be >= summary.phases(FramePhase.RenderDraw).p95Ms
  }

  "An input that reached the window before the application read it" should "have waited since then" in {
    val (timings, clock) = recorder()
    clock.advanceMs(10)
    timings.inputArrived(agoNanos = 4 * Ms)
    timings.inputApplyStarted()
    timings.drain().phases(FramePhase.InputQueue).p50Ms shouldBe 4.0
  }

  "A timing line from the SDL window" should "say it was presented when the swap returned" in {
    PresentPoint.tag("sdl3") shouldBe " backend=sdl3 presented=swap-end"
  }
