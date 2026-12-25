package com.serenity.diagnostics

import java.util.concurrent.atomic.AtomicLong

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A GL window's paint is the frame composited and flushed, then the swap, which also waits out any vsync. A keystroke
  * shown by such a paint carries both, so its paint can be told apart the way a layer's draw cycle and hop are.
  */
class PaintSwapSplitSpec extends AnyFlatSpec with Matchers:

  private val Ms = 1_000_000L

  private def paintedKey(paintMs: Long, swapMs: Long): KeyLatency =
    val now     = new AtomicLong(1_000_000_000L)
    val timings = FrameTimings(() => now.get())
    timings.keyLatency.setEnabled(true)
    val trace = timings.keyLatency
    trace.keyReceived(System.currentTimeMillis())
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.dispatchStarted()
    trace.keysApplied(1)
    trace.damageEmitted()
    trace.frameWoke()
    trace.frameModelRead()
    timings.framePublished()
    trace.frameEnded()
    val started = timings.paintStarted(PaintSource.Swap)
    now.addAndGet(paintMs * Ms): Unit
    timings.paintFinished(started, PaintSource.Swap, swapNanos = Some(swapMs * Ms))
    trace.drain().keys.headOption.getOrElse(fail("no key painted"))

  "A key shown by a swapped paint" should "split its paint into the flush before the swap and the swap" in {
    val key = paintedKey(paintMs = 5, swapMs = 3)
    key.stage(LatencyStage.Paint) shouldBe 5 * Ms
    key.splits.get(LatencySplit.PaintFlush) shouldBe Some(2 * Ms)
    key.splits.get(LatencySplit.PaintSwap) shouldBe Some(3 * Ms)
  }

  it should "name both in its log line" in {
    val line = paintedKey(paintMs = 5, swapMs = 3).logLine
    line should include("paint_flush=2.00")
    line should include("paint_swap=3.00")
  }

  it should "never give the swap more than the whole paint" in {
    val key = paintedKey(paintMs = 2, swapMs = 9)
    key.splits.get(LatencySplit.PaintSwap) shouldBe Some(2 * Ms)
    key.splits.get(LatencySplit.PaintFlush) shouldBe Some(0L)
  }
