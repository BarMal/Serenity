package com.serenity.perf

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.MoveRight
import com.serenity.rope.Balance
import com.serenity.state.manager.{SceneAhead, ScenePrefetch}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The PageDown frame row must time a frame onto rows its caches have not drawn, as a real PageDown is: the
  * `panes.split*.page_down_frame` rows alternate two pages, so after their first pair both come from caches.
  */
class FreshPageDownFramesSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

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

  "The scene prefetch" should "call off work on a page once a newer state is committed, and not before" in {
    val seen = LinkedBlockingQueue[(SceneAhead, () => Boolean)]()
    val (manager, _) = LaptopFrameBenchmarks.proseStateManager(
      scenePrefetch = caches =>
        ScenePrefetch.into(
          caches.wrappedLines,
          caches.authoritativeScene,
          (page, current) => seen.put(page -> current)
        )
    )
    def committed: AppState = manager.getCurrentState.unsafeRunSync()
    val _ = LaptopFrameBenchmarks.PersistingFrames(caches = manager.renderCaches).render(committed, Damage.Everything)
    manager.applyEvent(MoveRight).unsafeRunSync()
    // A page handed on for an earlier commit may still be in the queue, already called off.
    val current = Iterator
      .continually(
        Option(seen.poll(30, TimeUnit.SECONDS)).getOrElse(fail("no page was handed on for the latest state"))
      )
      .collectFirst { case (_, current) if current() => current }
      .getOrElse(fail("no page was handed on for the latest state"))
    manager.applyEvent(MoveRight).unsafeRunSync()

    current() shouldBe false
  }
