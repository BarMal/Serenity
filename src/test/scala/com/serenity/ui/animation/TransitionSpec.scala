package com.serenity.ui.animation

import scala.concurrent.duration.*

import com.serenity.ui.display.RefreshRate
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TransitionSpec extends AnyFlatSpec with Matchers:

  private val hidden  = AnimationPose(0f, 12f, 0.96f, 0f)
  private val opening = Transition(hidden, AnimationPose.Rest, 190.millis)

  "The resting pose" should "be where a panel sits with no animation: unmoved, full size, opaque" in {
    AnimationPose.Rest shouldBe AnimationPose(0f, 0f, 1f, 1f)
  }

  "A transition" should "start exactly at its first pose and end exactly at its last" in {
    opening.poseAt(Duration.Zero) shouldBe hidden
    opening.poseAt(190.millis) shouldBe AnimationPose.Rest
    opening.poseAt(1.second) shouldBe AnimationPose.Rest
  }

  it should "ease out: move every way at once, fast at first and never back" in {
    val poses = (0 to 190).map(ms => opening.poseAt(ms.millis))
    poses.map(_.opacity).sliding(2).foreach(pair => pair(1) should be >= pair(0))
    poses.map(_.offsetY).sliding(2).foreach(pair => pair(1) should be <= pair(0))
    opening.poseAt(95.millis).opacity should be > 0.5f
  }

  it should "move linearly when asked to, halfway at half time" in {
    val linear = opening.copy(easing = Easing.Linear)
    linear.poseAt(95.millis).opacity shouldBe 0.5f +- 1e-6f
    linear.poseAt(95.millis).offsetY shouldBe 6f +- 1e-5f
  }

  it should "have faded in by the share of its time it is given, and be moving still" in {
    val readable = opening.copy(fadeShare = 0.5f)
    readable.poseAt(95.millis).opacity shouldBe 1f
    readable.poseAt(95.millis).offsetY should be > 0f
    readable.poseAt(95.millis).offsetY shouldBe opening.poseAt(95.millis).offsetY
    readable.poseAt(40.millis).opacity should be < 1f
  }

  it should "be at its last pose from the start when it takes no time" in {
    opening.copy(duration = Duration.Zero).poseAt(Duration.Zero) shouldBe AnimationPose.Rest
  }

  "The ticks of a transition" should "fall once a frame, the last on the transition's end" in
    Vector(RefreshRate(60.0, assumed = false) -> 13L, RefreshRate(144.0, assumed = false) -> 29L).foreach {
      (refresh, ticks) =>
        val interval = AnimationSchedule.frameInterval(refresh)
        withClue(s"${refresh.hz} Hz: ") {
          AnimationSchedule.lastTick(interval, 190.millis) + 1 shouldBe ticks
          AnimationSchedule.timeOf(AnimationSchedule.lastTick(interval, 190.millis), interval, 190.millis) shouldBe
            190.millis
          AnimationSchedule.timeOf(1L, interval, 190.millis) shouldBe interval
        }
    }

  they should "skip to the newest tick due, not queue those a slow frame missed" in {
    val interval = AnimationSchedule.frameInterval(RefreshRate(60.0, assumed = false))
    AnimationSchedule.tickAt(interval * 3 + 1.milli, interval, 190.millis) shouldBe 3L
    AnimationSchedule.tickAt(1.second, interval, 190.millis) shouldBe AnimationSchedule.lastTick(interval, 190.millis)
  }

  they should "be a single tick for a transition that takes no time" in {
    val interval = AnimationSchedule.frameInterval(RefreshRate.Assumed60)
    AnimationSchedule.lastTick(interval, Duration.Zero) shouldBe 0L
  }
