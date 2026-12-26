package com.serenity.diagnostics

import java.util.concurrent.atomic.AtomicLong

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class KeyLatencyTraceSpec extends AnyFlatSpec with Matchers:
  import LatencyStage.*

  private val Ms = 1_000_000L

  /** A clock the test advances by hand, in nanoseconds. */
  final private class ManualClock:
    private val now                 = new AtomicLong(0L)
    def advanceMs(ms: Double): Unit = now.addAndGet((ms * Ms).toLong): Unit
    def read(): Long                = now.get()

  private val WallClockMs = 10_000L

  private def recorder(): (KeyLatencyTrace, ManualClock) =
    val clock = ManualClock()
    val trace = KeyLatencyTrace(() => clock.read(), () => WallClockMs)
    trace.setEnabled(true)
    (trace, clock)

  private def stagesMs(latency: KeyLatency): Map[LatencyStage, Double] =
    LatencyStage.values.map(stage => stage -> latency.stage(stage).toDouble / Ms).toMap

  private val oneKeystroke = KeyStamps(
    seq = 7,
    whenToEdtMs = 4,
    receivedAt = 0,
    enqueuedAt = Some(1 * Ms),
    dequeuedAt = Some(3 * Ms),
    applyStartedAt = Some(4 * Ms),
    appliedAt = Some(9 * Ms),
    damagedAt = Some(10 * Ms)
  )

  private val itsFrame = FrameStamps(
    wokeAt = 12 * Ms,
    deadlineAt = Some(20 * Ms),
    modelReadAt = Some(21 * Ms),
    publishedAt = Some(36 * Ms),
    paintStartedAt = Some(50 * Ms)
  )

  private val oneKeystrokeLine =
    "[LATENCY] seq=7 when_to_edt=4 edt_to_enqueue=1.00 queue=2.00 dispatch=1.00 apply=5.00 damage=1.00 " +
      "frame_wait=2.00 pacing_wait=8.00 pre_render=1.00 render=15.00 publish_to_paint=14.00 paint=3.00 total=53.00 ms"

  "KeyLatency.of" should "split a keystroke's time into consecutive stages that add up to the total" in {
    val latency = KeyLatency.of(oneKeystroke, itsFrame, paintFinishedAt = 53 * Ms)

    stagesMs(latency) shouldBe Map(
      EdtToEnqueue   -> 1.0,
      Queue          -> 2.0,
      Dispatch       -> 1.0,
      Apply          -> 5.0,
      Damage         -> 1.0,
      FrameWait      -> 2.0,
      PacingWait     -> 8.0,
      PreRender      -> 1.0,
      Render         -> 15.0,
      PublishToPaint -> 14.0,
      Paint          -> 3.0
    )
    latency.totalNanos shouldBe 53 * Ms
    latency.whenToEdtMs shouldBe 4
  }

  it should "charge a stage the keystroke overtook, or never passed through, as zero, keeping the total exact" in {
    val lateDamage = oneKeystroke.copy(damagedAt = Some(15 * Ms))
    val noDeadline = itsFrame.copy(deadlineAt = None)

    val overtaken = KeyLatency.of(lateDamage, itsFrame, paintFinishedAt = 53 * Ms)
    stagesMs(overtaken)(FrameWait) shouldBe 0.0
    stagesMs(overtaken)(PacingWait) shouldBe 5.0
    overtaken.totalNanos shouldBe 53 * Ms

    val skipped = KeyLatency.of(oneKeystroke, noDeadline, paintFinishedAt = 53 * Ms)
    stagesMs(skipped)(PacingWait) shouldBe 0.0
    stagesMs(skipped)(PreRender) shouldBe 9.0
    skipped.stageNanos.sum shouldBe skipped.totalNanos
  }

  "KeyLatency.logLine" should "name every stage in pipeline order, in milliseconds" in {
    KeyLatency.of(oneKeystroke, itsFrame, paintFinishedAt = 53 * Ms).logLine shouldBe oneKeystrokeLine
  }

  "LatencyWindow.summaryLine" should "give p50 and p95 for the OS-to-EDT gap, every stage and the total" in {
    def uniform(seq: Long, whenToEdtMs: Long, stageMs: Long) =
      KeyLatency(seq, whenToEdtMs, Vector.fill(LatencyStage.values.length)(stageMs * Ms), 11 * stageMs * Ms)
    val window = LatencyWindow(5000.0, Vector(uniform(0, 2, 1), uniform(1, 6, 3)), unpainted = 1)

    val stageParts = LatencyStage.values.toList.map(stage => s"${stage.label} p50=1.00 p95=3.00")
    window.summaryLine shouldBe
      ("[LATENCY] summary window=5.0s keys=2 unpainted=1 | when_to_edt p50=2.00 p95=6.00 | " +
        stageParts.mkString(" | ") + " | total p50=11.00 p95=33.00 | key_to_screen p50=13.00 p95=39.00 ms")
  }

  it should "add the OS-to-EDT gap to each keystroke's total before taking percentiles, since the total leaves it out" in {
    def key(seq: Long, whenToEdtMs: Long, totalMs: Long) =
      KeyLatency(seq, whenToEdtMs, Vector.fill(LatencyStage.values.length)(0L), totalMs * Ms)
    val window = LatencyWindow(5000.0, Vector(key(0, 40, 10), key(1, 0, 20)), unpainted = 0)

    // 40 + 10 = 50 and 0 + 20 = 20: the median of the sums is 20, which neither median of the parts (0 and 10) gives.
    window.summaryLine should include("when_to_edt p50=0.00 p95=40.00")
    window.summaryLine should include("total p50=10.00 p95=20.00 | key_to_screen p50=20.00 p95=50.00 ms")
  }

  it should "say so when no keystroke was painted" in {
    LatencyWindow(5000.0, Vector.empty, unpainted = 0).summaryLine shouldBe
      "[LATENCY] summary window=5.0s keys=0 unpainted=0 | no keystrokes"
  }

  "LatencyWindow.logLines" should "list each keystroke before the summary" in {
    val latency = KeyLatency.of(oneKeystroke, itsFrame, paintFinishedAt = 53 * Ms)
    val window  = LatencyWindow(5000.0, Vector(latency), unpainted = 0)

    window.logLines shouldBe Vector(oneKeystrokeLine, window.summaryLine)
  }

  private def arriveAndApply(trace: KeyLatencyTrace, keys: Int): Unit =
    (1 to keys).foreach { _ =>
      trace.keyReceived(WallClockMs)
      trace.keyEnqueued()
    }
    trace.keysDequeued(keys)
    trace.dispatchStarted()
    trace.keysApplied(keys)
    trace.damageEmitted()

  private def presentFrame(trace: KeyLatencyTrace): Unit =
    trace.frameWoke()
    trace.frameDeadlineReached()
    trace.frameModelRead()
    trace.framePublished()
    trace.frameEnded()
    trace.paintStarted()
    trace.paintFinished()

  /** One keystroke through every stage up to, but not including, the end of the paint that shows it. */
  private def paintStartedFor(trace: KeyLatencyTrace, clock: ManualClock): Unit =
    trace.keyReceived(WallClockMs)
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.dispatchStarted()
    trace.keysApplied(1)
    trace.damageEmitted()
    trace.frameWoke()
    trace.frameDeadlineReached()
    trace.frameModelRead()
    clock.advanceMs(1)
    trace.framePublished()
    trace.frameEnded()
    trace.paintStarted()

  "KeyLatencyTrace.firstKeyPainted" should "stay incomplete until the paint showing a keystroke has finished" in {
    val (trace, clock) = recorder()

    paintStartedFor(trace, clock)
    trace.firstKeyPainted.isDone shouldBe false

    trace.paintFinished()
    trace.firstKeyPainted.isDone shouldBe true
  }

  it should "stay incomplete when a paint shows no keystroke" in {
    val (trace, _) = recorder()

    trace.paintStarted()
    trace.paintFinished()

    trace.firstKeyPainted.isDone shouldBe false
  }

  it should "stay complete after the window is drained" in {
    val (trace, clock) = recorder()
    paintStartedFor(trace, clock)
    trace.paintFinished()

    trace.drain()

    trace.firstKeyPainted.isDone shouldBe true
  }

  it should "stay incomplete while tracing is off" in {
    val (trace, clock) = recorder()
    trace.setEnabled(false)

    paintStartedFor(trace, clock)
    trace.paintFinished()

    trace.firstKeyPainted.isDone shouldBe false
  }

  "KeyLatencyTrace" should "follow one keystroke from the event thread to the end of the paint showing it" in {
    val (trace, clock) = recorder()

    trace.keyReceived(WallClockMs - 4)
    clock.advanceMs(1)
    trace.keyEnqueued()
    clock.advanceMs(2)
    trace.keysDequeued(1)
    clock.advanceMs(1)
    trace.dispatchStarted()
    clock.advanceMs(5)
    trace.keysApplied(1)
    clock.advanceMs(1)
    trace.damageEmitted()
    clock.advanceMs(2)
    trace.frameWoke()
    clock.advanceMs(8)
    trace.frameDeadlineReached()
    clock.advanceMs(1)
    trace.frameModelRead()
    clock.advanceMs(15)
    trace.framePublished()
    clock.advanceMs(1)
    trace.frameEnded()
    clock.advanceMs(13)
    trace.paintStarted()
    clock.advanceMs(3)
    trace.paintFinished()

    trace.drain().keys.map(_.logLine) shouldBe Vector(oneKeystrokeLine.replace("seq=7", "seq=0"))
  }

  it should "show a keystroke in the first frame to read the model after its damage, not one already under way" in {
    val (trace, clock) = recorder()

    arriveAndApply(trace, keys = 1)
    trace.frameWoke()
    trace.frameDeadlineReached()
    trace.frameModelRead()
    clock.advanceMs(2)
    arriveAndApply(trace, keys = 1)
    clock.advanceMs(10)
    trace.framePublished()
    trace.frameEnded()
    clock.advanceMs(1)
    presentFrame(trace)

    val painted = trace.drain().keys
    painted.map(_.seq) shouldBe Vector(0L, 1L)
    painted.map(latency => latency.stage(FrameWait).toDouble / Ms) shouldBe Vector(0.0, 11.0)
  }

  it should "stamp keystrokes in arrival order when a batch is applied over several dispatches" in {
    val (trace, clock) = recorder()

    (1 to 3).foreach { _ =>
      trace.keyReceived(WallClockMs)
      trace.keyEnqueued()
    }
    trace.keysDequeued(3)
    trace.dispatchStarted()
    clock.advanceMs(2)
    trace.keysApplied(2)
    clock.advanceMs(1)
    trace.dispatchStarted()
    clock.advanceMs(4)
    trace.keysApplied(1)
    trace.damageEmitted()
    presentFrame(trace)

    val painted = trace.drain().keys
    painted.map(latency => latency.stage(Dispatch).toDouble / Ms) shouldBe Vector(0.0, 0.0, 3.0)
    painted.map(latency => latency.stage(Apply).toDouble / Ms) shouldBe Vector(2.0, 2.0, 4.0)
  }

  it should "count keystrokes whose frame published nothing as unpainted" in {
    val (trace, _) = recorder()

    arriveAndApply(trace, keys = 2)
    trace.frameWoke()
    trace.frameModelRead()
    trace.frameEnded()
    trace.paintStarted()
    trace.paintFinished()

    val window = trace.drain()
    window.keys shouldBe empty
    window.unpainted shouldBe 2
  }

  it should "report a keystroke once when its paint finishes before the frame's render returns" in {
    val (trace, _) = recorder()

    arriveAndApply(trace, keys = 1)
    trace.frameWoke()
    trace.frameModelRead()
    trace.framePublished()
    trace.paintStarted()
    trace.paintFinished()
    trace.frameEnded()
    trace.paintStarted()
    trace.paintFinished()

    val window = trace.drain()
    window.keys.map(_.seq) shouldBe Vector(0L)
    window.unpainted shouldBe 0
  }

  it should "drop a frame that reads no keystroke, leaving later keystrokes to the next one" in {
    val (trace, _) = recorder()

    trace.frameWoke()
    trace.frameModelRead()
    arriveAndApply(trace, keys = 1)
    trace.framePublished()
    trace.frameEnded()
    trace.paintStarted()
    trace.paintFinished()
    trace.drain().keys shouldBe empty

    presentFrame(trace)
    trace.drain().keys.map(_.seq) shouldBe Vector(0L)
  }

  it should "record nothing while disabled" in {
    val clock = ManualClock()
    val trace = KeyLatencyTrace(() => clock.read(), () => WallClockMs)

    arriveAndApply(trace, keys = 2)
    presentFrame(trace)

    trace.isEnabled shouldBe false
    trace.pendingKeys shouldBe empty
    val window = trace.drain()
    window.keys shouldBe empty
    window.unpainted shouldBe 0
  }

  it should "start afresh when toggled, so nothing half-recorded before is reported after" in {
    val (trace, _) = recorder()

    arriveAndApply(trace, keys = 1)
    trace.setEnabled(false)
    trace.setEnabled(true)
    presentFrame(trace)

    trace.pendingKeys shouldBe empty
    trace.drain().keys shouldBe empty
  }

  it should "start a new window on each drain" in {
    val (trace, clock) = recorder()

    arriveAndApply(trace, keys = 1)
    presentFrame(trace)
    clock.advanceMs(5000)
    val first = trace.drain()

    first.keys should have size 1
    first.elapsedMs shouldBe 5000.0
    trace.drain().keys shouldBe empty
  }

  "FrameTimings" should "pass its dispatch, publish and paint points on to the keystroke trace" in {
    val clock   = ManualClock()
    val timings = FrameTimings(() => clock.read())
    timings.keyLatency.setEnabled(true)

    timings.keyLatency.keyReceived(System.currentTimeMillis())
    timings.keyLatency.keyEnqueued()
    timings.keyLatency.keysDequeued(1)
    clock.advanceMs(1)
    timings.inputApplyStarted()
    clock.advanceMs(2)
    timings.keyLatency.keysApplied(1)
    timings.inputApplyFinished()
    timings.keyLatency.damageEmitted()
    timings.keyLatency.frameWoke()
    timings.keyLatency.frameModelRead()
    clock.advanceMs(3)
    timings.framePublished()
    timings.keyLatency.frameEnded()
    clock.advanceMs(4)
    val paintStart = timings.paintStarted()
    clock.advanceMs(5)
    timings.paintFinished(paintStart)

    val painted = timings.keyLatency.drain().keys
    painted.map(latency => latency.stage(Dispatch).toDouble / Ms) shouldBe Vector(1.0)
    painted.map(latency => latency.stage(Apply).toDouble / Ms) shouldBe Vector(2.0)
    painted.map(latency => latency.stage(Render).toDouble / Ms) shouldBe Vector(3.0)
    painted.map(latency => latency.stage(PublishToPaint).toDouble / Ms) shouldBe Vector(4.0)
    painted.map(latency => latency.stage(Paint).toDouble / Ms) shouldBe Vector(5.0)
  }

  it should "leave the keystroke trace off unless asked" in {
    FrameTimings().keyLatency.isEnabled shouldBe false
  }

  "LatencyWindow.summaryLine" should "name the backend and where it counts a frame as presented, once the backend is known" in {
    val skia = LatencyWindow(5000.0, Vector.empty, unpainted = 0, backend = "skia")
    skia.summaryLine shouldBe
      "[LATENCY] summary backend=skia presented=draw-cycle-end window=5.0s keys=0 unpainted=0 | no keystrokes"

    val java2d = LatencyWindow(5000.0, Vector.empty, unpainted = 0, backend = "java2d")
    java2d.summaryLine shouldBe
      "[LATENCY] summary backend=java2d presented=paint-end window=5.0s keys=0 unpainted=0 | no keystrokes"
  }

  "KeyLatencyTrace.drain" should "carry the backend it was made for into the window" in {
    val clock = ManualClock()
    val trace = KeyLatencyTrace(() => clock.read(), () => WallClockMs, backend = "skia")
    trace.setEnabled(true)

    trace.drain().backend shouldBe "skia"
    trace.drain().summaryLine should include("backend=skia presented=draw-cycle-end")
  }

  "A keystroke's stage split" should "carry the batch's apply stages and the frame's render stages, after the total" in {
    val key =
      oneKeystroke.copy(splits =
        Map(
          LatencySplit.ApplyDecode      -> 1 * Ms,
          LatencySplit.ApplyPlacement   -> 2 * Ms,
          LatencySplit.ApplyTypedCommit -> 3 * Ms
        )
      )
    val frame = itsFrame.copy(splits = Map(LatencySplit.RenderLayout -> 4 * Ms, LatencySplit.RenderFlush -> 6 * Ms))

    val latency = KeyLatency.of(key, frame, paintFinishedAt = 53 * Ms)

    latency.splits shouldBe Map(
      LatencySplit.ApplyDecode      -> 1 * Ms,
      LatencySplit.ApplyPlacement   -> 2 * Ms,
      LatencySplit.ApplyTypedCommit -> 3 * Ms,
      LatencySplit.RenderLayout     -> 4 * Ms,
      LatencySplit.RenderFlush      -> 6 * Ms
    )
    latency.logLine shouldBe oneKeystrokeLine.stripSuffix(" ms") +
      " apply_decode=1.00 apply_placement=2.00 apply_typed_commit=3.00 render_layout=4.00 render_flush=6.00 ms"
  }

  it should "add no field to a keystroke that has none" in {
    KeyLatency.of(oneKeystroke, itsFrame, paintFinishedAt = 53 * Ms).splits shouldBe empty
  }

  it should "give each stage that any keystroke has a p50 and p95 row after key_to_screen, and no row for the others" in {
    val with4 = KeyLatency.of(
      oneKeystroke.copy(splits = Map(LatencySplit.ApplyDecode -> 4 * Ms)),
      itsFrame,
      paintFinishedAt = 53 * Ms
    )
    val without = KeyLatency.of(oneKeystroke, itsFrame, paintFinishedAt = 53 * Ms)
    val window  = LatencyWindow(5000.0, Vector(with4, without), unpainted = 0)

    window.summaryLine should include("key_to_screen p50=")
    window.summaryLine should endWith("| apply_decode p50=0.00 p95=4.00 ms")
    window.summaryLine should not include "render_draw"
  }

  it should "attribute the apply stages measured in a dispatch to the keystrokes that dispatch applied, and no later one" in {
    val (trace, clock) = recorder()
    trace.keyReceived(System.currentTimeMillis())
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.dispatchStarted()
    trace.applyStageMeasured(LatencySplit.ApplyDecode, 2 * Ms)
    trace.applyStageMeasured(LatencySplit.ApplyDecode, 1 * Ms)
    trace.keysApplied(1)
    trace.keyReceived(System.currentTimeMillis())
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.dispatchStarted()
    trace.applyStageMeasured(LatencySplit.ApplyTypedStep, 5 * Ms)
    trace.keysApplied(1)
    trace.damageEmitted()
    clock.advanceMs(1)
    trace.frameWoke()
    trace.frameModelRead()
    trace.framePublished()
    trace.frameEnded()
    trace.paintStarted()
    trace.paintFinished()

    trace.drain().keys.map(_.splits) shouldBe Vector(
      Map(LatencySplit.ApplyDecode    -> 3 * Ms),
      Map(LatencySplit.ApplyTypedStep -> 5 * Ms)
    )
  }

  it should "attribute the render stages of a frame to its keystrokes, even when the paint finished before they were known" in {
    val (trace, clock) = recorder()
    trace.keyReceived(System.currentTimeMillis())
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.dispatchStarted()
    trace.keysApplied(1)
    trace.damageEmitted()
    clock.advanceMs(1)
    trace.frameWoke()
    trace.frameModelRead()
    trace.framePublished()
    trace.paintStarted()
    trace.paintFinished()
    trace.frameStaged(Map(LatencySplit.RenderLayout -> 2 * Ms, LatencySplit.RenderDraw -> 7 * Ms))
    trace.frameEnded()

    trace.drain().keys.map(_.splits) shouldBe Vector(
      Map(LatencySplit.RenderLayout -> 2 * Ms, LatencySplit.RenderDraw -> 7 * Ms)
    )
  }

  it should "map the frame phases that have a split to it, and no other" in {
    LatencySplit.ofPhase(FramePhase.ApplyTypedStep) shouldBe Some(LatencySplit.ApplyTypedStep)
    LatencySplit.ofPhase(FramePhase.RenderFlush) shouldBe Some(LatencySplit.RenderFlush)
    LatencySplit.ofPhase(FramePhase.ApplyDamage) shouldBe None
    LatencySplit.ofPhase(FramePhase.Paint) shouldBe None
  }

  "KeyLatencyTrace" should "say which paint source completed each keystroke" in {
    val (trace, clock) = recorder()

    trace.keyReceived(WallClockMs)
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.dispatchStarted()
    trace.keysApplied(1)
    trace.damageEmitted()
    trace.frameWoke()
    trace.frameDeadlineReached()
    trace.frameModelRead()
    trace.framePublished()
    trace.frameEnded()
    clock.advanceMs(1)
    trace.paintStarted()
    clock.advanceMs(1)
    trace.paintFinished(PaintSource.Layer)

    val window = trace.drain()
    window.keys.map(_.paintedBy) shouldBe Vector(Some(PaintSource.Layer))
    window.summaryLine should include("keys=1 unpainted=0 painted_by layer=1 |")
  }

  it should "leave a keystroke to the layer's draw when a canvas paint under the layer came first" in {
    val (trace, clock) = recorder()

    trace.keyReceived(WallClockMs)
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.dispatchStarted()
    trace.keysApplied(1)
    trace.damageEmitted()
    trace.frameWoke()
    trace.frameDeadlineReached()
    trace.frameModelRead()
    trace.framePublished()
    trace.frameEnded()
    clock.advanceMs(1)
    trace.paintStarted(PaintSource.CanvasUnderLayer)
    clock.advanceMs(1)
    trace.paintFinished(PaintSource.CanvasUnderLayer)
    trace.drain().keys shouldBe empty

    trace.paintStarted(PaintSource.Layer)
    clock.advanceMs(5)
    trace.paintFinished(PaintSource.Layer)
    val window = trace.drain()
    window.keys.map(_.paintedBy) shouldBe Vector(Some(PaintSource.Layer))
    window.keys.head.stage(Paint) shouldBe 5 * Ms
  }

  "A key the window system stamped on a clock of its own" should "be timed from that stamp, to the nanosecond" in {
    val (trace, clock) = recorder()
    clock.advanceMs(10)
    trace.keySent(agoNanos = 3_250_000L)
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.keysApplied(1)
    trace.damageEmitted()
    trace.frameWoke()
    trace.frameModelRead()
    trace.framePublished()
    clock.advanceMs(2)
    trace.paintStarted(PaintSource.Swap)
    trace.paintFinished(PaintSource.Swap)

    val key = trace.drain().keys.headOption.getOrElse(fail("the key was not painted"))
    stagesMs(key)(EdtToEnqueue) shouldBe 3.25
    key.whenToEdtMs shouldBe 0
    key.keyToScreenNanos shouldBe 5_250_000L
    key.paintedBy shouldBe Some(PaintSource.Swap)
  }
