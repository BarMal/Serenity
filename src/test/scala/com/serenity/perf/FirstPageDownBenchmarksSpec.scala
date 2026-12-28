package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.state.manager.WrapAhead
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The first PageDown of a session is fast because the page it needs was wrapped ahead of it (#2489, #2880). The row
  * that times it must fail when that stops happening, not just take longer.
  */
class FirstPageDownBenchmarksSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global

  "The first PageDown row" should "find its page already wrapped" in
    FirstPageDownBenchmarks.benchmarks.foreach { row =>
      row.prepareCall()
      noException should be thrownBy row.verify()
    }

  "A first PageDown with nothing wrapped ahead" should "wrap its page on the input path" in {
    val session = FirstPageDownBenchmarks.sessionWith(_ => WrapAhead.none)

    session.wrapsDuring(session.pageDown()) should be > 0L
  }
