package com.serenity.perf

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import cats.effect.{IO, Resource}
import com.serenity.testkit.StateManagerOwner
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

  // A fixture's state manager held by the suite's owner until the suite ends kept every call's session alive: about
  // 18 sessions a page-down row, 2.1 GB of the full suite's 3 GB.
  it should "release what each fixture acquired once its call is done, so one call's fixture at most is alive" in {
    val built    = new AtomicInteger(0)
    val released = new AtomicReference[Set[Int]](Set.empty)
    val alive    = new AtomicReference[List[Int]](Nil)
    def fixture(using owner: StateManagerOwner): Int =
      owner.own(Resource.make(IO(built.incrementAndGet()))(id => IO(released.updateAndGet(_ + id)).void))

    val _ = BenchmarkRunner.runBenchmark(
      BenchmarkRunner.Benchmark.fresh("laptop.test.released", Warmups, Iterations)(fixture)(
        verify = _ => (),
        run = id => alive.updateAndGet(((1 to built.get).toSet -- released.get).size :: _)
      )
    )

    alive.get should not be empty
    alive.get.distinct shouldBe List(1)
    released.get shouldBe (1 to built.get).toSet
  }
