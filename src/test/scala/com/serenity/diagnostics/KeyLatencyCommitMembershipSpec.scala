package com.serenity.diagnostics

import java.util.concurrent.atomic.AtomicLong

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which frame shows a keystroke when the model's commits are known (#3039): the earliest frame that read the commit
  * the keystroke landed in, whenever its stamps came.
  */
class KeyLatencyCommitMembershipSpec extends AnyFlatSpec with Matchers:

  private val WallClockMs = 10_000L

  private def recorder(): (KeyLatencyTrace, AtomicLong) =
    val clock = new AtomicLong(0L)
    val trace = KeyLatencyTrace(() => clock.get(), () => WallClockMs)
    trace.setEnabled(true)
    (trace, clock)

  /** A keystroke up to its apply; when it is stamped applied, and with which commit, is the caller's. */
  private def dispatched(trace: KeyLatencyTrace): Unit =
    trace.keyReceived(WallClockMs)
    trace.keyEnqueued()
    trace.keysDequeued(1)
    trace.dispatchStarted()

  private def shown(trace: KeyLatencyTrace): Unit =
    trace.framePublished()
    trace.frameEnded()
    trace.paintStarted()
    trace.paintFinished()

  "A frame that read the commit a keystroke landed in" should "show it even when its damage is stamped after the read" in {
    val (trace, _) = recorder()
    dispatched(trace)
    trace.keysApplied(1, commit = Some(5L))
    trace.frameWoke()
    trace.frameModelRead(read = Some(5L))
    trace.damageEmitted()
    shown(trace)
    trace.drain().keys.map(_.seq) shouldBe Vector(0L)
  }

  it should "show it when the keystroke is stamped applied only after the read, while the frame is under way" in {
    val (trace, _) = recorder()
    dispatched(trace)
    trace.frameWoke()
    trace.frameModelRead(read = Some(5L))
    trace.keysApplied(1, commit = Some(5L))
    trace.damageEmitted()
    shown(trace)
    trace.drain().keys.map(_.seq) shouldBe Vector(0L)
  }

  it should "show it when the keystroke is stamped applied after the frame was published, before its paint" in {
    val (trace, _) = recorder()
    dispatched(trace)
    trace.frameWoke()
    trace.frameModelRead(read = Some(5L))
    trace.framePublished()
    trace.frameEnded()
    trace.keysApplied(1, commit = Some(5L))
    trace.damageEmitted()
    trace.paintStarted()
    trace.paintFinished()
    trace.drain().keys.map(_.seq) shouldBe Vector(0L)
  }

  it should "complete it at once when the keystroke is stamped applied after the frame was already painted" in {
    val (trace, _) = recorder()
    dispatched(trace)
    trace.frameWoke()
    trace.frameModelRead(read = Some(5L))
    shown(trace)
    trace.keysApplied(1, commit = Some(5L))
    trace.drain().keys.map(_.seq) shouldBe Vector(0L)
  }

  "A keystroke committed after a frame's read" should "wait for a frame that read its commit" in {
    val (trace, _) = recorder()
    dispatched(trace)
    trace.frameWoke()
    trace.frameModelRead(read = Some(5L))
    trace.keysApplied(1, commit = Some(6L))
    trace.damageEmitted()
    shown(trace)
    trace.drain().keys shouldBe empty
    trace.frameWoke()
    trace.frameModelRead(read = Some(6L))
    shown(trace)
    trace.drain().keys.map(_.seq) shouldBe Vector(0L)
  }
