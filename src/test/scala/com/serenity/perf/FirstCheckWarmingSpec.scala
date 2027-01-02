package com.serenity.perf

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The first-check rows build a whole opening for every call, so the runner's warm-up alone types only a couple of keys
  * before a row is timed, and the row then times faster or slower by what the rows before it had warmed. This guards
  * the warm-up that makes each row time the same alone as after its siblings; `scripts/first_check_order.py` measures
  * that it does.
  */
class FirstCheckWarmingSpec extends AnyFlatSpec with Matchers:

  "The first-check rows" should "type their warming keys once in a launch, before the first row is verified" in {
    val warming = FirstCheckTypingBenchmarks.Warming(keys = 3)
    val rows    = FirstCheckTypingBenchmarks.rows(warming)
    warming.timesRun shouldBe 0

    rows.foreach(_.prepare())

    warming.timesRun shouldBe 1
    warming.keysTyped shouldBe 3
  }

  they should "warm with hundreds of keys, not the couple the runner's warm-up types" in {
    FirstCheckTypingBenchmarks.WarmingKeys should be >= 300
  }

  they should "each warm the first key into a session just opened on ten fresh openings of their own" in {
    FirstCheckTypingBenchmarks.rows(FirstCheckTypingBenchmarks.Warming(keys = 0)).map(_.warmups).distinct shouldBe
      List(10)
  }
