package com.serenity.testkit

import org.scalatest.Tag

/** Marks a test that reads the JVM-wide used heap and forces full collections to do it, or that measures allocation
  * through `SettledAllocation`, which keeps measuring for a minute when the JIT has not settled. In the parallel suite
  * another suite's allocation lands inside the reading, and the forced collections stall every other suite's IO runtime
  * (`AppRuntimeFirstFrameThemeSpec` missed its 20 s startup budget beside `FootprintBenchmarksSpec`). Excluded from
  * `sbt test` (see `build.sbt`'s `Test / test / testOptions`) and run alone by the `heapMeasurementTest` command.
  *
  * `FootprintBenchmarksSpec` no longer depends on that isolation to be right: it measures in a JVM of its own
  * (`FootprintChild`), so it holds beside any other suite. It keeps the tag only to stay out of the main shards' time
  * budget. The allocation specs still need to run alone.
  */
object HeapMeasurementTest extends Tag("com.serenity.testkit.HeapMeasurementTest")
