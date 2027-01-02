package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.config.MotionSetting
import com.serenity.ui.animation.MotionLevel
import com.serenity.ui.theme.appearance.{OsMotion, OsMotionDetector}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SystemMotionSpec extends AnyFlatSpec with Matchers:

  final private class Asked:
    private val waiting = new AtomicReference(Vector.empty[IO[Unit]])
    private val says    = new AtomicReference(false)
    private val asks    = new AtomicReference(0)
    val told            = new AtomicReference(Vector.empty[Boolean])

    val motion: SystemMotion = SystemMotion(
      new OsMotionDetector:
        def detect: IO[OsMotion] = IO(asks.updateAndGet(_ + 1)) >> IO(OsMotion(List("GNOME" -> Some(says.get))))
      ,
      effect => waiting.updateAndGet(_ :+ effect): Unit,
      answer => IO(told.updateAndGet(_ :+ answer.reduces): Unit)
    )

    def systemReduces(reduces: Boolean): Unit = says.set(reduces)
    def answered(): Unit                      = waiting.getAndSet(Vector.empty).foreach(_.unsafeRunSync())

    def times: Int =
      answered()
      asks.get

  "The system" should "be asked once, without waiting, however often it is looked at" in {
    val asked = new Asked
    asked.systemReduces(true)

    asked.motion.reduces shouldBe false
    asked.answered()
    asked.motion.reduces shouldBe true
    asked.motion.reduces shouldBe true
    asked.times shouldBe 1
  }

  it should "be asked again once the window is come back to, its last answer standing meanwhile" in {
    val asked = new Asked
    asked.systemReduces(true)
    val _ = asked.motion.reduces
    asked.answered()

    asked.systemReduces(false)
    asked.motion.askAgain()
    asked.motion.reduces shouldBe true
    asked.answered()
    asked.motion.reduces shouldBe false
    asked.times shouldBe 2
  }

  it should "be told of when its answer changes, and not each time it gives the same" in {
    val asked = new Asked
    for says <- List(false, false, true, true, false) do
      asked.systemReduces(says)
      asked.motion.askAgain()
      val _ = asked.motion.reduces
      asked.answered()
    asked.told.get shouldBe Vector(false, true, false)
  }

  "The motion setting" should "follow the system only when told to, and otherwise not look at it" in {
    val asked = new Asked

    MotionSetting.Full.level(asked.motion.reduces) shouldBe MotionLevel.Full
    MotionSetting.Reduced.level(asked.motion.reduces) shouldBe MotionLevel.Reduced
    MotionSetting.Off.level(asked.motion.reduces) shouldBe MotionLevel.Off
    asked.times shouldBe 0

    MotionSetting.System.level(systemReduces = false) shouldBe MotionLevel.Full
    MotionSetting.System.level(systemReduces = true) shouldBe MotionLevel.Reduced
  }
