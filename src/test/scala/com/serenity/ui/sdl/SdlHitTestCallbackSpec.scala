package com.serenity.ui.sdl

import java.lang.foreign.{Arena, Linker, ValueLayout}

import scala.annotation.tailrec

import com.serenity.ui.sdl.SdlLayouts.HitTest
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The hit-test SDL calls, called the way SDL does: through its native code, with a native `SDL_Point`. No library is
  * needed for that.
  */
class SdlHitTestCallbackSpec extends AnyFlatSpec with Matchers:

  private val regions =
    ChromeRegions(400, 300, draggable = IArray(SdlRect(0, 0, 400, 30)), controls = IArray(SdlRect(360, 0, 40, 30)), 5)

  /** Asks `callback` about each point as SDL would, through its native entry point. */
  private def asked(callback: SdlHitTestCallback, arena: Arena)(points: (Int, Int)*): List[Int] =
    val call  = Linker.nativeLinker().downcallHandle(callback.stub, SdlHitTestCallback.Descriptor)
    val point = arena.allocate(SdlLayouts.PointSize, 4)
    points.toList.map { (x, y) =>
      point.set(ValueLayout.JAVA_INT, SdlLayouts.offset("SDL_Point.x"), x)
      point.set(ValueLayout.JAVA_INT, SdlLayouts.offset("SDL_Point.y"), y)
      call.invokeExact(0L, point.address(), 0L): Int
    }

  "SDL's hit-test" should "call every point the application's until regions are published" in {
    val arena = Arena.ofConfined()
    try asked(SdlHitTestCallback.in(arena), arena)((0, 0), (100, 15)) shouldBe List.fill(2)(HitTest.Normal.id)
    finally arena.close()
  }

  it should "answer from the regions last published" in {
    val arena = Arena.ofConfined()
    try
      val callback = SdlHitTestCallback.in(arena)
      callback.publish(regions)
      asked(callback, arena)((0, 0), (100, 15), (370, 15), (200, 150)) shouldBe
        List(HitTest.ResizeTopLeft, HitTest.Draggable, HitTest.Normal, HitTest.Normal).map(_.id)
      callback.publish(ChromeRegions.None)
      asked(callback, arena)((100, 15)) shouldBe List(HitTest.Normal.id)
    finally arena.close()
  }

  it should "allocate nothing to answer, once warm" in {
    val arena = Arena.ofConfined()
    try
      val callback = SdlHitTestCallback.in(arena)
      callback.publish(regions)
      val call  = Linker.nativeLinker().downcallHandle(callback.stub, SdlHitTestCallback.Descriptor)
      val point = arena.allocate(SdlLayouts.PointSize, 4)
      // A plain loop: a closure over a range would box the index, which is the spec's allocation, not the callback's.
      @tailrec def ask(times: Int): Unit =
        if times > 0 then
          point.set(ValueLayout.JAVA_INT, 0L, times % 400)
          val _ = call.invokeExact(0L, point.address(), 0L): Int
          ask(times - 1)
      ask(200000)
      val threads = java.lang.management.ManagementFactory.getThreadMXBean
        .asInstanceOf[com.sun.management.ThreadMXBean]
      val before = threads.getCurrentThreadAllocatedBytes
      ask(100000)
      val perCall = (threads.getCurrentThreadAllocatedBytes - before).toDouble / 100000
      perCall should be < 1.0
    finally arena.close()
  }
