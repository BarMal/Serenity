package com.serenity.state.manager

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import com.serenity.rope.Balance
import com.serenity.state.models.AppState
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Laying out ahead runs off the input path, where nothing would see it fail. A failed run is reported, not dropped: it
  * used to vanish inside a `Try`, which hid real errors in the app and turned them into timeouts in the specs that wait
  * for it.
  */
class WrapAheadFailureSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val direct: Executor = _.run()

  private val now: QuietTimer = new QuietTimer:
    def after(delay: FiniteDuration)(task: Runnable): () => Unit =
      task.run()
      () => ()

  private def recording(): (WrapAhead.PrepareFailures, AtomicReference[Vector[Throwable]]) =
    val logged = new AtomicReference(Vector.empty[Throwable])
    (WrapAhead.PrepareFailures(failure => logged.updateAndGet(_ :+ failure): Unit), logged)

  "A run of laying out ahead that fails" should "be reported with its exception" in {
    val (failures, logged) = recording()
    val boom               = new IllegalStateException("missing text snapshot")

    WrapAhead.prefetching(_ => throw boom, now, direct, failures = failures).after(AppState.initial)

    (failures.count, logged.get) shouldBe ((1L, Vector(boom)))
  }

  it should "be logged once for each kind of failure, and counted every time" in {
    val (failures, logged) = recording()
    val first              = new IllegalStateException("first")
    val second             = new IllegalStateException("second")
    val other              = new ArithmeticException("other")
    val thrown             = Iterator(first, second, other)

    val ahead = WrapAhead.prefetching(_ => throw thrown.next(), now, direct, failures = failures)
    (1 to 3).foreach(_ => ahead.after(AppState.initial))

    (failures.count, logged.get) shouldBe ((3L, Vector(first, other)))
  }

  "A run that succeeds" should "report nothing" in {
    val (failures, logged) = recording()

    WrapAhead.prefetching(_ => (), now, direct, failures = failures).after(AppState.initial)

    (failures.count, logged.get) shouldBe ((0L, Vector.empty))
  }

  "Laying out the page a move went to" should "report a failed run too" in {
    val (failures, logged) = recording()
    val boom               = new IllegalStateException("paged")

    ScenePrefetch.scheduled(_ => throw boom, now, direct, failures = failures).after(AppState.initial)

    logged.get should contain(boom)
  }
