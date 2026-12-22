package com.serenity.text

import java.lang.management.ManagementFactory

import scala.annotation.tailrec
import scala.concurrent.duration.*

/** Bytes the current thread allocates running `work` once the JIT has settled on it; `None` on a JVM that cannot count
  * per-thread allocation.
  *
  * Optimised code allocates no more than the code it replaces, and when it is ready depends on how busy the compiler
  * is, not on how many times `work` has run (#2785). So the probe keeps running `work` and reports the least one run
  * allocated, once that has held for `settleFor`, or once `giveUpAfter` has passed.
  */
object AllocationProbe:

  private val WarmUpRuns = 200

  private val allocationBean = ManagementFactory.getThreadMXBean match
    case bean: com.sun.management.ThreadMXBean if bean.isThreadAllocatedMemorySupported =>
      if !bean.isThreadAllocatedMemoryEnabled then bean.setThreadAllocatedMemoryEnabled(true)
      Some(bean)
    case _ => None

  def allocatedBytes(work: => Any): Option[Long] =
    allocatedBytes(settleFor = 1.second, giveUpAfter = 15.seconds)(work)

  def allocatedBytes(settleFor: FiniteDuration, giveUpAfter: FiniteDuration)(work: => Any): Option[Long] =
    allocationBean.map { bean =>
      val threadId = Thread.currentThread().threadId()
      def once(): Long =
        val before = bean.getThreadAllocatedBytes(threadId)
        work
        bean.getThreadAllocatedBytes(threadId) - before
      (1 to WarmUpRuns).foreach(_ => work)
      val giveUpAt = System.nanoTime() + giveUpAfter.toNanos
      @tailrec def settle(least: Long, leastSince: Long): Long =
        val now = System.nanoTime()
        if now - leastSince >= settleFor.toNanos || now >= giveUpAt then least
        else
          val bytes = once()
          if bytes < least then settle(bytes, System.nanoTime()) else settle(least, leastSince)
      settle(once(), System.nanoTime())
    }
