package com.serenity.frontend

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A window presents frames on its own thread, some time after they are published and sometimes several at once; what a
  * presentation showed is the newest frame it covered, and the commits that frame drew (#3225).
  */
class PresentedFrameTrackerSpec extends AnyFlatSpec with Matchers:

  "A frame presented after it was published" should "report the commits it drew" in {
    val tracker = PresentedFrameTracker[Long]()
    tracker.published(frame = 1, drawn = 7) shouldBe None
    tracker.shown(frames = 1) shouldBe Some(7L)
  }

  "A presentation covering several frames" should "report the newest of them once" in {
    val tracker = PresentedFrameTracker[Long]()
    tracker.published(frame = 1, drawn = 7) shouldBe None
    tracker.published(frame = 2, drawn = 9) shouldBe None
    tracker.shown(frames = 2) shouldBe Some(9L)
    tracker.shown(frames = 2) shouldBe None
  }

  "A presentation that lags a publish" should "report only the frames it showed" in {
    val tracker = PresentedFrameTracker[Long]()
    tracker.published(frame = 1, drawn = 7) shouldBe None
    tracker.published(frame = 2, drawn = 9) shouldBe None
    tracker.shown(frames = 1) shouldBe Some(7L)
    tracker.shown(frames = 2) shouldBe Some(9L)
  }

  "A frame presented before its publish was recorded" should "be reported when it is" in {
    val tracker = PresentedFrameTracker[Long]()
    tracker.shown(frames = 1) shouldBe None
    tracker.published(frame = 1, drawn = 7) shouldBe Some(7L)
  }

  "A frame recorded with no new frame published" should "stand for the frame already on screen" in {
    val tracker = PresentedFrameTracker[Long]()
    tracker.published(frame = 1, drawn = 7) shouldBe None
    tracker.shown(frames = 1) shouldBe Some(7L)
    tracker.published(frame = 1, drawn = 8) shouldBe Some(8L)
  }
