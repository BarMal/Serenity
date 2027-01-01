package com.serenity.ui.sdl

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, ValueLayout}
import java.lang.invoke.{MethodHandles, MethodType}
import java.util.concurrent.atomic.AtomicReference

import scala.annotation.unused
import scala.util.control.NonFatal

import com.serenity.ui.sdl.SdlLayouts.HitTest

/** The `SDL_HitTest` a window drawing its own title bar gives SDL, answering from the [[ChromeRegions]] last published.
  * SDL calls it on the thread that pumps events, on every pointer motion; the regions are published from wherever the
  * layout is made.
  */
final private[sdl] class SdlHitTestCallback private (regions: AtomicReference[ChromeRegions], val stub: MemorySegment):

  def publish(next: ChromeRegions): Unit = regions.set(next)

private[sdl] object SdlHitTestCallback:

  // The three pointers arrive as 64-bit integers, which every 64-bit C calling convention passes as it does a pointer:
  // an address parameter would make a segment object on every call. The point is read through one segment made once.
  private val Memory: MemorySegment = MemorySegment.NULL.reinterpret(Long.MaxValue)

  val Descriptor: FunctionDescriptor =
    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG)

  private val X = SdlLayouts.offset("SDL_Point.x")
  private val Y = SdlLayouts.offset("SDL_Point.y")

  /** The callback's body. Nothing may escape it, as an exception out of an upcall ends the process, and it reads the
    * point and the regions without allocating; `try` rather than `Either` keeps it so.
    */
  final class Answer(regions: AtomicReference[ChromeRegions]):

    def answer(@unused window: Long, point: Long, @unused data: Long): Int =
      try
        regions.get.hitTest(Memory.get(ValueLayout.JAVA_INT, point + X), Memory.get(ValueLayout.JAVA_INT, point + Y)).id
      catch case NonFatal(_) => HitTest.Normal.id

  /** A callback whose code lives as long as `arena`, which must outlast every window it is given to. */
  def in(arena: Arena): SdlHitTestCallback =
    val regions = new AtomicReference(ChromeRegions.None)
    val answer = MethodHandles
      .lookup()
      .findVirtual(
        classOf[Answer],
        "answer",
        MethodType.methodType(Integer.TYPE, java.lang.Long.TYPE, java.lang.Long.TYPE, java.lang.Long.TYPE)
      )
      .bindTo(Answer(regions))
    SdlHitTestCallback(regions, Linker.nativeLinker().upcallStub(answer, Descriptor, arena))
