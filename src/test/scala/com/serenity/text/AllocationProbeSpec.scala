package com.serenity.text

import java.util.concurrent.atomic.{AtomicLong, AtomicReference}

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The probe reports what `work` allocates once the JIT has settled on it (#2785): a sample taken while the compiler is
  * still behind measures code that is not yet optimised, and allocates more than the code it becomes.
  */
class AllocationProbeSpec extends AnyFlatSpec with Matchers:

  private val sink = AtomicReference[AnyRef]()

  /** Allocates `bytes` for `allocatesFor` after its first run and nothing after: code the compiler catches up with. */
  private def settling(allocatesFor: FiniteDuration, bytes: Int): () => Unit =
    val startedAt = AtomicLong(0L)
    () =>
      val now   = System.nanoTime()
      val start = startedAt.updateAndGet(started => if started == 0L then now else started)
      if now - start < allocatesFor.toNanos then sink.set(new Array[Byte](bytes))

  "The allocation probe" should "report what the work allocates once it has settled, not before" in {
    val work = settling(allocatesFor = 300.millis, bytes = 64 * 1024)

    AllocationProbe.allocatedBytes(work()).foreach(_ should be < 1024L)
  }

  it should "report what the work allocates every time it runs" in
    AllocationProbe.allocatedBytes(sink.set(new Array[Long](1000))).foreach(_ should be >= 8000L)

  it should "give up waiting for work that never settles, with the least it saw" in {
    val startedAt = System.nanoTime()
    def shrinking(): Unit =
      val elapsedMicros = (System.nanoTime() - startedAt) / 1000
      sink.set(new Array[Byte]((10_000_000 / (elapsedMicros + 1)).toInt + 16))

    val began    = System.nanoTime()
    val reported = AllocationProbe.allocatedBytes(settleFor = 200.millis, giveUpAfter = 1.second)(shrinking())
    val took     = (System.nanoTime() - began).nanos

    took should be < 3.seconds
    reported.foreach(_ should be > 0L)
  }
