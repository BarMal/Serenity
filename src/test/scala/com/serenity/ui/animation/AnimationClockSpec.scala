package com.serenity.ui.animation

import scala.concurrent.duration.*

import cats.effect.testkit.TestControl
import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import com.serenity.state.effects.DelayClock
import com.serenity.testkit.ManualDelayClock
import com.serenity.ui.display.RefreshRate
import fs2.concurrent.SignallingRef
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AnimationClockSpec extends AnyFlatSpec with Matchers:

  private val at60     = RefreshRate(60.0, assumed = false)
  private val interval = AnimationSchedule.frameInterval(at60)
  private val hidden   = AnimationPose(0f, 12f, 0.96f, 0f)
  private val opening  = Transition(hidden, AnimationPose.Rest, 190.millis)
  private val ticks    = AnimationSchedule.lastTick(interval, opening.duration) + 1

  private def poseOf(transition: Transition, tick: Long): AnimationPose =
    transition.poseAt(AnimationSchedule.timeOf(tick, interval, transition.duration))

  /** What the sink was handed, in order, and the failures reported. */
  final private case class Rig(
      clock: ManualDelayClock,
      shown: SignallingRef[IO, Vector[Option[AnimationPose]]],
      failures: Ref[IO, Vector[Throwable]]
  ):
    def shownCount(count: Int): IO[Vector[Option[AnimationPose]]] =
      shown.waitUntil(_.size >= count).timeout(10.seconds) >> shown.get

    def advanceFrames(count: Int): IO[Unit] = clock.advance(interval * count.toLong)

  private def withClock[A](sink: (Rig, Option[AnimationPose]) => IO[Unit] = (_, _) => IO.unit)(
    body: (Rig, AnimationClock) => IO[A]
  ): A =
    (for
      delay    <- ManualDelayClock.create
      shown    <- SignallingRef.of[IO, Vector[Option[AnimationPose]]](Vector.empty)
      failures <- Ref.of[IO, Vector[Throwable]](Vector.empty)
      rig = Rig(delay, shown, failures)
      result <- AnimationClock
        .resource(
          at60,
          pose => sink(rig, pose) >> shown.update(_ :+ pose),
          error => failures.update(_ :+ error),
          delay
        )
        .use(body(rig, _))
    yield result).timeout(30.seconds).unsafeRunSync()

  /** Plays a transition to its end a frame at a time and gives what was shown. */
  private def playedThrough(
    rig: Rig,
    clock: AnimationClock,
    transition: Transition
  ): IO[Vector[Option[AnimationPose]]] =
    val count = AnimationSchedule.lastTick(interval, transition.duration).toInt + 1
    for
      base <- rig.shown.get.map(_.size)
      _    <- clock.start(transition)
      _    <- rig.shownCount(base + 1)
      _ <- (1 until count).toList.foldLeft(IO.unit)((done, n) =>
        done >> rig.advanceFrames(1) >> rig.shownCount(base + n + 1).void
      )
      _     <- clock.awaitIdle.timeout(10.seconds)
      shown <- rig.shown.get
    yield shown

  "A transition" should "show every frame's pose, from its first to its last, then say it has ended, once" in {
    val shown = withClock()((rig, clock) => playedThrough(rig, clock, opening))
    shown.size shouldBe ticks + 1
    shown.head shouldBe Some(hidden)
    shown(shown.size - 2) shouldBe Some(AnimationPose.Rest)
    shown.last shouldBe None
    shown.init shouldBe (0L until ticks).map(tick => Some(poseOf(opening, tick))).toVector
  }

  it should "show only the newest pose after a stall, not every frame it missed" in {
    val shown = withClock() { (rig, clock) =>
      for
        _     <- clock.start(opening)
        _     <- rig.shownCount(1)
        _     <- rig.advanceFrames(3)
        _     <- rig.shownCount(2)
        _     <- IO.cede.replicateA_(50)
        shown <- rig.shown.get
      yield shown
    }
    shown shouldBe Vector(Some(hidden), Some(poseOf(opening, 3L)))
  }

  it should "show just its last pose, then end, with no wait, when it takes no time" in {
    val shown = withClock() { (rig, clock) =>
      clock.start(opening.copy(duration = Duration.Zero)) >> clock.awaitIdle.timeout(10.seconds) >> rig.shown.get
    }
    shown shouldBe Vector(Some(AnimationPose.Rest), None)
  }

  "A transition started over another" should "take over from it without saying the first one ended" in {
    val closing = Transition(AnimationPose.Rest, hidden, 120.millis)
    val shown = withClock() { (rig, clock) =>
      for
        _     <- clock.start(opening)
        _     <- rig.shownCount(1)
        _     <- rig.advanceFrames(1)
        _     <- rig.shownCount(2)
        _     <- playedThrough(rig, clock, closing)
        shown <- rig.shown.get
      yield shown
    }
    shown.count(_.isEmpty) shouldBe 1
    shown.last shouldBe None
    shown(shown.size - 2) shouldBe Some(hidden)
  }

  "Retargeting" should "start the new transition from the pose on screen, with no end in between" in {
    val shown = withClock() { (rig, clock) =>
      for
        _      <- clock.start(opening)
        _      <- rig.shownCount(1)
        _      <- rig.advanceFrames(4)
        _      <- rig.shownCount(2)
        onShow <- clock.current
        _      <- clock.retarget(hidden, 120.millis)
        _      <- rig.shownCount(3)
        shown  <- rig.shown.get
      yield (onShow, shown)
    }
    val (onScreen, poses) = shown
    onScreen shouldBe Some(poseOf(opening, 4L))
    poses(2) shouldBe onScreen
    poses.count(_.isEmpty) shouldBe 0
  }

  "The clock" should "end a transition only once showing its end has returned" in {
    val shown = withClock(sink = (_, pose) => IO.whenA(pose.isEmpty)(IO.sleep(50.millis))) { (rig, clock) =>
      for
        _     <- clock.start(Transition(hidden, AnimationPose.Rest, interval * 2))
        _     <- rig.shownCount(1)
        _     <- rig.advanceFrames(2)
        _     <- clock.awaitIdle.timeout(10.seconds)
        shown <- rig.shown.get
      yield shown
    }
    shown.last shouldBe None
  }

  it should "not show a second pose while the first is still being shown, however much time passes" in {
    val (callsWhileBlocked, shown) = (for
      delay <- ManualDelayClock.create
      gate  <- Deferred[IO, Unit]
      calls <- SignallingRef.of[IO, Vector[Option[AnimationPose]]](Vector.empty)
      result <- AnimationClock
        .resource(
          at60,
          pose => calls.update(_ :+ pose) >> IO.whenA(pose.contains(hidden))(gate.get),
          _ => IO.unit,
          delay
        )
        .use { clock =>
          for
            _       <- clock.start(opening)
            _       <- calls.waitUntil(_.nonEmpty)
            _       <- delay.advance(interval * 5)
            _       <- IO.cede.replicateA_(50)
            blocked <- calls.get
            _       <- gate.complete(())
            _       <- calls.waitUntil(_.size >= 2)
            after   <- calls.get
          yield (blocked, after)
        }
    yield result).timeout(30.seconds).unsafeRunSync()
    callsWhileBlocked shouldBe Vector(Some(hidden))
    shown shouldBe Vector(Some(hidden), Some(poseOf(opening, 5L)))
  }

  it should "say a cancelled transition has ended, once" in {
    val shown = withClock() { (rig, clock) =>
      for
        _     <- clock.start(opening)
        _     <- rig.shownCount(1)
        _     <- rig.advanceFrames(1)
        _     <- rig.shownCount(2)
        _     <- clock.cancel
        _     <- clock.awaitIdle.timeout(10.seconds)
        _     <- rig.advanceFrames(20)
        _     <- IO.cede.replicateA_(50)
        shown <- rig.shown.get
      yield shown
    }
    shown shouldBe Vector(Some(hidden), Some(poseOf(opening, 1L)), None)
  }

  it should "say a transition has ended, once, when the clock is closed in the middle of it" in {
    val shown = (for
      delay <- ManualDelayClock.create
      shown <- SignallingRef.of[IO, Vector[Option[AnimationPose]]](Vector.empty)
      _ <- AnimationClock
        .resource(at60, pose => shown.update(_ :+ pose), _ => IO.unit, delay)
        .use(clock => clock.start(opening) >> shown.waitUntil(_.nonEmpty))
      after <- shown.get
    yield after).timeout(30.seconds).unsafeRunSync()
    shown shouldBe Vector(Some(hidden), None)
  }

  it should "say a transition has ended, once, when showing a pose fails, and go on to play the next" in {
    val boom = new RuntimeException("present failed")
    val result = withClock(sink =
      (rig, pose) =>
        rig.shown.get.flatMap(shown => IO.raiseWhen(pose.contains(poseOf(opening, 1L)) && shown.size == 1)(boom))
    ) { (rig, clock) =>
      for
        _      <- clock.start(opening)
        _      <- rig.shownCount(1)
        _      <- rig.advanceFrames(1)
        _      <- clock.awaitIdle.timeout(10.seconds)
        failed <- rig.failures.get
        before <- rig.shown.get
        _      <- clock.start(opening.copy(duration = Duration.Zero))
        _      <- clock.awaitIdle.timeout(10.seconds)
        after  <- rig.shown.get
      yield (failed, before, after)
    }
    val (failed, before, after) = result
    failed shouldBe Vector(boom)
    before shouldBe Vector(Some(hidden), None)
    after.drop(before.size) shouldBe Vector(Some(AnimationPose.Rest), None)
  }

  it should "leave nothing waiting on time once a transition has ended, nor before one starts" in {
    def parked(program: AnimationClock => IO[Unit]): (Boolean, Boolean) =
      val run = AnimationClock
        .resource(at60, _ => IO.unit, _ => IO.unit, DelayClock.real)
        .use(clock => program(clock) >> IO.never)
      (for
        control  <- TestControl.execute(run)
        _        <- control.tickFor(1.minute)
        finished <- control.results
        idle     <- control.isDeadlocked
      yield (finished.isEmpty, idle)).unsafeRunSync()

    parked(_ => IO.unit) shouldBe ((true, true))
    parked(clock => clock.start(opening) >> clock.awaitIdle) shouldBe ((true, true))
  }
