package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Resource}
import com.serenity.testkit.StateManagerOwner
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A row that opens a session for each call has to open it in that call's own owner, which is released once the call
  * has been measured. A session opened in the suite's owner instead lives, with its background work, until the whole
  * suite has run: the rows after it are timed beside it, and a run that opens hundreds of them runs out of heap.
  */
class FreshFixtureOwnerSpec extends AnyFlatSpec with Matchers:

  "Every novel row that opens a session for each call" should "open it in the call's own owner, not the suite's" in {
    StateManagerOwner.scoped {
      val suite      = summon[StateManagerOwner]
      val suiteOwned = AtomicInteger(0)
      val counting = new StateManagerOwner:
        def own[A](resource: Resource[IO, A]): A =
          val _ = suiteOwned.incrementAndGet()
          suite.own(resource)
      val rows = NovelBenchmarks.benchmarks(using global, counting).filter(_.freshFixture.isDefined)

      val kept = rows.filter { row =>
        val before = suiteOwned.get
        row.prepareCall()
        row.finishCall()
        suiteOwned.get != before
      }

      rows should not be empty
      withClue("rows whose fixture the suite's owner kept: ")(kept.map(_.name) shouldBe empty)
    }
  }
