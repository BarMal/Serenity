package com.serenity.perf

import cats.effect.unsafe.IORuntime
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The PageDown frame row must time a frame onto rows its caches have not drawn, as a real PageDown is: the
  * `panes.split*.page_down_frame` rows alternate two pages, so after their first pair both come from caches.
  */
class FreshPageDownFramesSpec extends AnyFlatSpec with Matchers:

  private given IORuntime = IORuntime.global

  "The fresh PageDown frame row" should "draw a whole new page, pixel for pixel as a frame from scratch would" in
    FreshPageDownFrames.benchmarks.foreach { row =>
      row.prepareCall()
      noException should be thrownBy row.verify()
    }

  "A fresh PageDown fixture" should "move its pane down by most of a page" in {
    val fixture = FreshPageDownFrames.fixture()
    val before  = fixture.viewportBefore
    val after   = fixture.viewportAfter

    (after.topLine - before.topLine) should be >= (before.visibleLines / 2)
  }

  "The prefetched PageDown fixture" should "have laid the page out ahead before it pages" in {
    noException should be thrownBy FreshPageDownFrames.fixture(prefetched = true)
  }
