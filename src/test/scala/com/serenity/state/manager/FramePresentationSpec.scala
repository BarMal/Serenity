package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.testkit.VirtualTime.runVirtual
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Background work waits for a frame showing the state it would otherwise race to be on screen, or for its fallback
  * when no frame comes (#3225).
  */
class FramePresentationSpec extends AnyFlatSpec with Matchers:

  private val fallback = 150.millis

  /** When, on the virtual clock, a wait for `atLeast` returned, with `present` run alongside it. */
  private def waited(atLeast: Long, present: FramePresentation => IO[Unit]): FiniteDuration =
    runVirtual(
      FramePresentation.create.flatMap { presentation =>
        (presentation.awaitPresented(atLeast, fallback) >> IO.monotonic, present(presentation)).parMapN((at, _) => at)
      }
    )

  "A wait" should "end when a frame showing that commit is presented" in {
    waited(3, presentation => IO.sleep(20.millis) >> presentation.presented(3)) shouldBe 20.millis
  }

  it should "end when a frame showing a later commit is presented" in {
    waited(3, presentation => IO.sleep(20.millis) >> presentation.presented(5)) shouldBe 20.millis
  }

  it should "not end for a frame showing an earlier commit" in {
    waited(3, presentation => IO.sleep(20.millis) >> presentation.presented(2)) shouldBe fallback
  }

  it should "end at its fallback when no frame is presented" in {
    waited(3, _ => IO.unit) shouldBe fallback
  }

  it should "end at once when such a frame was presented before it began" in {
    runVirtual(
      FramePresentation.create.flatMap(presentation =>
        presentation.presented(4) >> presentation.awaitPresented(3, fallback) >> IO.monotonic
      )
    ) shouldBe Duration.Zero
  }

  "Waits on different commits" should "each end with the frame that shows theirs" in {
    val ends = runVirtual(
      FramePresentation.create.flatMap { presentation =>
        (
          presentation.awaitPresented(2, fallback) >> IO.monotonic,
          presentation.awaitPresented(4, fallback) >> IO.monotonic,
          IO.sleep(10.millis) >> presentation.presented(2) >> IO.sleep(10.millis) >> presentation.presented(4)
        ).parMapN((first, second, _) => (first, second))
      }
    )
    ends shouldBe ((10.millis, 20.millis))
  }

  "A presentation after a wait's fallback" should "be harmless, and leave no waiter behind" in {
    runVirtual(
      FramePresentation.create.flatMap { presentation =>
        presentation.awaitPresented(3, fallback) >> presentation.presented(3) >> presentation.waiting
      }
    ) shouldBe 0
  }
