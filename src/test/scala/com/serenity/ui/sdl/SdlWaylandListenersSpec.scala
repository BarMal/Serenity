package com.serenity.ui.sdl

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemoryLayout, MemorySegment, ValueLayout}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The listeners libwayland calls, called the way it does: each event through its entry in the listener's table of
  * function pointers, with the arguments in C. No compositor or library is needed for that.
  */
class SdlWaylandListenersSpec extends AnyFlatSpec with Matchers:
  import SdlWaylandSeatsSpec.*

  private val Registry = 0x1000L
  private val Surface  = 0x2000L
  private val Toplevel = 0x3000L

  /** Calls event `index` of `table`, whose signature `layouts` gives, with `arguments`. */
  private def call(table: MemorySegment, layouts: List[MemoryLayout], index: Int, arguments: Any*): Unit =
    val entry  = table.getAtIndex(ValueLayout.ADDRESS, index.toLong)
    val handle = Linker.nativeLinker().downcallHandle(entry, FunctionDescriptor.ofVoid(layouts*))
    val _      = handle.invokeWithArguments(arguments.map(_.asInstanceOf[AnyRef])*)

  private def withListeners[A](use: (SdlWaylandListeners, Arena, Requests, SdlWaylandSeats) => A): A =
    val arena = Arena.ofConfined()
    try
      val listeners = SdlWaylandListeners.in(arena)
      val requests  = Requests()
      val seats     = SdlWaylandSeats(requests, Registry, Surface, Toplevel)
      listeners.tell(Some(seats))
      use(listeners, arena, requests, seats)
    finally arena.close()

  import SdlWaylandListeners.{PointerEvents, RegistryEvents, SeatEvents}

  "The Wayland listeners" should "have one entry for each event of the object at version 1" in
    withListeners { (listeners, _, _, _) =>
      List(listeners.registry -> RegistryEvents, listeners.seat -> SeatEvents, listeners.pointer -> PointerEvents)
        .foreach { (table, events) =>
          table.byteSize shouldBe events.size * ValueLayout.ADDRESS.byteSize
          (0 until events.size).map(table.getAtIndex(ValueLayout.ADDRESS, _).address()) should not contain 0L
        }
    }

  they should "carry the compositor's events to the window's seats, through native code" in
    withListeners { (listeners, arena, requests, seats) =>
      val name  = arena.allocateFrom("wl_seat").address()
      val other = arena.allocateFrom("wl_output").address()
      call(listeners.registry, RegistryEvents(0)._2, 0, 0L, Registry, 4, other, 4)
      call(listeners.registry, RegistryEvents(0)._2, 0, 0L, Registry, 7, name, 9)
      call(listeners.seat, SeatEvents(0)._2, 0, 0L, seatOf(7), SdlWaylandSeats.PointerCapability)
      call(listeners.seat, SeatEvents(1)._2, 1, 0L, seatOf(7), name)
      val pointer = pointerOf(seatOf(7))
      call(listeners.pointer, PointerEvents(0)._2, 0, 0L, pointer, 1, Surface, 256, 256)
      call(listeners.pointer, PointerEvents(2)._2, 2, 0L, pointer, 10, 512, 512)
      call(listeners.pointer, PointerEvents(4)._2, 4, 0L, pointer, 11, 0, 2560)
      call(listeners.pointer, PointerEvents(3)._2, 3, 0L, pointer, 42, 12, SdlWaylandSeats.LeftButton, 1)
      seats.beginMove() shouldBe true
      call(listeners.pointer, PointerEvents(3)._2, 3, 0L, pointer, 43, 13, SdlWaylandSeats.LeftButton, 1)
      call(listeners.pointer, PointerEvents(1)._2, 1, 0L, pointer, 44, Surface)
      seats.beginMove() shouldBe false
      call(listeners.registry, RegistryEvents(1)._2, 1, 0L, Registry, 7)
      requests.made shouldBe Vector(
        Made.BindSeat(7),
        Made.Pointer(seatOf(7)),
        Made.Move(Toplevel, seatOf(7), 42),
        Made.Destroy(pointer),
        Made.Destroy(seatOf(7))
      )
    }

  they should "tell nobody once the window's seats are gone" in
    withListeners { (listeners, arena, requests, _) =>
      listeners.tell(None)
      call(listeners.registry, RegistryEvents(0)._2, 0, 0L, Registry, 7, arena.allocateFrom("wl_seat").address(), 9)
      requests.made shouldBe empty
    }
