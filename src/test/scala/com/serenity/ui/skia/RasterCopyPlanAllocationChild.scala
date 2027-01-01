package com.serenity.ui.skia

import scala.util.Random

import com.serenity.text.{AllocationInChildJvm, AllocationProbe}
import com.serenity.ui.renderer.DeviceArea

/** What [[RasterCopyPlan.disjoint]] and the band-by-band merge it replaced allocate for a typing frame's squiggles,
  * measured in a JVM of its own with escape analysis off (#2785).
  *
  * The claim is about the algorithms. In the test JVM, which every suite shares, whether escape analysis removes an
  * allocation depends on what the JIT has seen and when it gets to the code, so either side's figure moved by a fifth
  * from run to run. Without escape analysis both figures are the same in every run.
  */
object RasterCopyPlanAllocationChild:

  val areas: List[DeviceArea] = DisjointAreas.runsOfSquiggles(Random(3), lines = 40, perLine = 32)

  def main(args: Array[String]): Unit =
    val before = AllocationProbe.allocatedBytes(DisjointAreas.Reference.disjoint(areas))
    val after  = AllocationProbe.allocatedBytes(RasterCopyPlan.disjoint(areas))
    System.out.println(AllocationInChildJvm.report(before, after))
    System.exit(0)

  /** The child's `(before, after)` in bytes; `None` on a JVM that cannot count per-thread allocation. */
  def measured(): Either[String, Option[(Long, Long)]] =
    AllocationInChildJvm.measured(getClass.getName.stripSuffix("$"))
