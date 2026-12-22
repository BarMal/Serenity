package com.serenity.perf

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A benchmark of something that happens once per fixture, such as the first PageDown in a session, needs a new fixture
  * for every timed call, built where the clock does not see it.
  */
class BenchmarkFreshSamplesSpec extends AnyFlatSpec with Matchers:

  private val Warmups    = 2
  private val Iterations = 5

  "A benchmark measuring fresh fixtures" should "never run twice on the same one" in {
    val built = new AtomicInteger(0)
    val used  = new AtomicReference[List[Int]](Nil)

    val _ = BenchmarkRunner.runBenchmark(
      BenchmarkRunner.Benchmark.fresh("laptop.test.fresh", Warmups, Iterations)(built.incrementAndGet())(
        verify = _ => (),
        run = fixture => used.updateAndGet(fixture :: _)
      )
    )

    used.get should not be empty
    used.get.distinct should have size used.get.size
  }

  it should "leave building the fixture out of the time and take one call per sample" in {
    val result = BenchmarkRunner.runBenchmark(
      BenchmarkRunner.Benchmark.fresh("laptop.test.slow_fixture", Warmups, Iterations)(Thread.sleep(20))(
        verify = _ => (),
        run = _ => 1
      )
    )

    result.batch shouldBe 1
    result.iterations shouldBe Iterations
    result.maxMs should be < 20.0
  }

  it should "leave building the fixture out of the allocation" in {
    val result = BenchmarkRunner.runBenchmark(
      BenchmarkRunner.Benchmark.fresh("laptop.test.big_fixture", Warmups, Iterations)(new Array[Byte](4_000_000))(
        verify = _ => (),
        run = _.length
      )
    )

    result.allocationP50Bytes.exists(_ < 4_000_000L) shouldBe true
  }

  it should "verify a fixture of its own" in {
    val built    = new AtomicInteger(0)
    val verified = new AtomicReference[Option[Int]](None)
    val used     = new AtomicReference[List[Int]](Nil)

    val _ = BenchmarkRunner.runBenchmark(
      BenchmarkRunner.Benchmark.fresh("laptop.test.verified", Warmups, Iterations)(built.incrementAndGet())(
        verify = fixture => verified.set(Some(fixture)),
        run = fixture => used.updateAndGet(fixture :: _)
      )
    )

    verified.get shouldBe Some(1)
    used.get should not contain 1
  }
