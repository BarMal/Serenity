package com.serenity

import java.lang.management.ManagementFactory
import javax.management.ObjectName

import com.serenity.testkit.HeapMeasurementTest
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A render spec reads a frame's pixels one at a time, millions of times a run. Each read made a Skia object that was
  * never closed, and the cleaners they left behind made G1 pause for 100-355 ms and held hundreds of MB (#3378). A
  * frame now reads and stamps through objects of its own, closed with it.
  */
class SkiaFramePixelReadsSpec extends AnyFlatSpec with Matchers:

  private val Reads = 20_000

  /** Skia objects whose cleaner is still registered, after a full collection: the class histogram jcmd prints. */
  private def liveSkiaCleaners(): Long =
    val histogram = ManagementFactory.getPlatformMBeanServer
      .invoke(
        ObjectName("com.sun.management:type=DiagnosticCommand"),
        "gcClassHistogram",
        Array[AnyRef](Array.empty[String]),
        Array(classOf[Array[String]].getName)
      )
      .toString
    histogram.linesIterator
      .find(_.trim.endsWith("org.jetbrains.skia.impl.CleanableImpl"))
      .flatMap(_.trim.split("\\s+").lift(1).flatMap(_.toLongOption))
      .getOrElse(0L)

  "Reading a frame's pixels one at a time" should "leave no Skia object behind for each read" taggedAs
    HeapMeasurementTest in {
      val frame = SkiaFrames.newFrame(8, 8)
      frame.fill(0x123456)
      val before = liveSkiaCleaners()
      (0 until Reads).foreach(read => frame.rgbAt(read % 8, (read / 8) % 8) & 0xffffff shouldBe 0x123456)
      val after = liveSkiaCleaners()
      frame.close()
      (after - before) should be < (Reads / 20).toLong
    }

  "Stamping a frame's pixels one at a time" should "leave no Skia object behind for each stamp" taggedAs
    HeapMeasurementTest in {
      val frame  = SkiaFrames.newFrame(8, 8)
      val before = liveSkiaCleaners()
      (0 until Reads).foreach(stamp => frame.stamp(stamp % 8, (stamp / 8) % 8, 0xabcdef))
      val after = liveSkiaCleaners()
      frame.rgbAt(3, 3) & 0xffffff shouldBe 0xabcdef
      frame.close()
      (after - before) should be < (Reads / 20).toLong
    }

  "Closing a frame" should "be safe to do twice" in {
    val frame = SkiaFrames.newFrame(4, 4)
    frame.rgbAt(0, 0)
    frame.close()
    noException should be thrownBy frame.close()
  }
