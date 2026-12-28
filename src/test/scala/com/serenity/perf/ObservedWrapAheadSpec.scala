package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.FiniteDuration

import com.serenity.state.manager.QuietTimer
import com.serenity.state.models.AppState
import com.serenity.testkit.TestMeasure
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The wrap-ahead runs on several threads, so a run for an older commit can finish after the newest one's. */
class ObservedWrapAheadSpec extends AnyFlatSpec with Matchers:

  private val immediately: QuietTimer = new QuietTimer:
    def after(delay: FiniteDuration)(task: Runnable): () => Unit =
      task.run()
      () => ()

  private def aState: AppState = LaptopFrameBenchmarks.proseStateOf("Some prose.")

  "An observed wrap-ahead" should "count the newest commit as wrapped when an older run finishes after it" in {
    val (older, newest) = (aState, aState)
    val commit          = new AtomicReference[AppState => Unit](_ => ())
    val observed = ObservedWrapAhead(
      immediately,
      _.run(),
      wrap = (state, _) => if state eq older then commit.get()(newest)
    )
    commit.set(observed.into(TestMeasure.wrapCache()).after)

    commit.get()(older)

    observed.latestIsWrapped shouldBe true
  }

  it should "not count the newest commit as wrapped when only an older one was" in {
    val held     = new AtomicReference[List[Runnable]](Nil)
    val observed = ObservedWrapAhead(immediately, task => held.updateAndGet(_ :+ task): Unit, wrap = (_, _) => ())
    val ahead    = observed.into(TestMeasure.wrapCache())
    ahead.after(aState)
    ahead.after(aState)

    held.get.take(1).foreach(_.run())
    observed.latestIsWrapped shouldBe false

    held.get.drop(1).foreach(_.run())
    observed.latestIsWrapped shouldBe true
  }

  it should "not count a commit as wrapped when wrapping it failed" in {
    val observed =
      ObservedWrapAhead(immediately, _.run(), wrap = (_, _) => throw new IllegalStateException("cannot wrap"))

    observed.into(TestMeasure.wrapCache()).after(aState)

    observed.latestIsWrapped shouldBe false
  }

  it should "fail its wait with the exception a run threw, not time out" in {
    val boom     = new IllegalStateException("missing text snapshot")
    val observed = ObservedWrapAhead(immediately, _.run(), wrap = (_, _) => throw boom)
    observed.into(TestMeasure.wrapCache()).after(aState)

    observed.awaitLatest.attempt.unsafeRunSync()(using cats.effect.unsafe.implicits.global) shouldBe Left(boom)
  }
