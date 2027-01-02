package com.serenity.ui.layout

import com.serenity.testkit.TestMeasure
import com.serenity.text.{AllocationInChildJvm, AllocationProbe}
import com.serenity.ui.layout.WrapFixtures.*

/** What fitting one row of a long paragraph allocates, measured in a JVM of its own with escape analysis off (#2785),
  * and how many characters the fit measured to find where the row ends.
  */
object RowFitAllocationChild:

  val WidthPx = 900

  private val paragraph = ("The quick brown fox jumps over the lazy dog while the writer keeps typing. " * 40).trim

  private val sink = new java.util.concurrent.atomic.AtomicReference[AnyRef]()

  def main(args: Array[String]): Unit =
    val layout    = layouts.find(_.name == "default-prose").getOrElse(sys.error("WrapFixtures has no default-prose"))
    val memos     = TestMeasure.layoutMemos()
    val spec      = keyFor(paragraph, layout, WidthPx)
    val measured  = ParagraphMeasurement(spec, 0, Int.MaxValue, memos.measuring(spec.measuredLayout), memos.boundaries)
    val fitLength = measured.measuredFit(0, WidthPx).map(_.length.toLong)
    val bytes     = AllocationProbe.allocatedBytes(sink.set(measured.measuredFit(0, WidthPx)))
    System.out.println(AllocationInChildJvm.report(bytes, fitLength))
    System.exit(0)

  /** The child's `(bytes, characters fitted)`; `None` on a JVM that cannot count per-thread allocation. */
  def measured(): Either[String, Option[(Long, Long)]] =
    AllocationInChildJvm.measured(getClass.getName.stripSuffix("$"))
