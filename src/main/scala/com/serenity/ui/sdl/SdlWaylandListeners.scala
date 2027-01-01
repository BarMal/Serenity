package com.serenity.ui.sdl

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemoryLayout, MemorySegment, ValueLayout}
import java.lang.invoke.{MethodHandles, MethodType}
import java.util.concurrent.atomic.AtomicReference

import scala.annotation.unused
import scala.util.control.NonFatal

/** The listeners of the registry, seats and pointers a borderless window binds on Wayland: arrays of function pointers
  * to upcalls, one for each event the object has at version 1, which libwayland calls on the thread that pumps SDL's
  * events. They tell the [[SdlWaylandSeats]] of the window that has them, and nobody once it closes.
  *
  * An exception out of an upcall ends the process, so nothing escapes one. Every pointer arrives as a 64-bit integer,
  * as SDL's hit-test does, so the frequent motion events make no segment objects.
  */
final private[sdl] class SdlWaylandListeners private (
    target: AtomicReference[Option[SdlWaylandSeats]],
    val registry: MemorySegment,
    val seat: MemorySegment,
    val pointer: MemorySegment
):

  /** Who is told of the events from now on. */
  def tell(seats: Option[SdlWaylandSeats]): Unit = target.set(seats)

  /** What the window's seats ask of the compositor, with these listeners on what they bind. */
  def requests(wayland: SdlWayland): SdlWaylandSeats.Requests = new SdlWaylandSeats.Requests:
    def bindSeat(registry: Long, name: Int): Long = listened(wayland.bindSeat(registry, name), seat)
    def pointer(seat: Long): Long                 = listened(wayland.pointer(seat), SdlWaylandListeners.this.pointer)
    def destroy(proxy: Long): Unit                = wayland.destroy(proxy)
    def move(toplevel: Long, seat: Long, serial: Int): Unit = wayland.move(toplevel, seat, serial)

    private def listened(proxy: Long, listener: MemorySegment): Long =
      if proxy != 0L then
        val _ = wayland.addListener(proxy, listener)
      proxy

private[sdl] object SdlWaylandListeners:

  private val Memory: MemorySegment = MemorySegment.NULL.reinterpret(Long.MaxValue)

  private val P = ValueLayout.JAVA_LONG
  private val I = ValueLayout.JAVA_INT

  /** The events' C signatures, each led by the listener's data and the object, in the order the protocol declares them.
    */
  val RegistryEvents: List[(String, List[MemoryLayout])] = List(
    "global"        -> List(P, P, I, P, I),
    "global_remove" -> List(P, P, I)
  )

  val SeatEvents: List[(String, List[MemoryLayout])] = List(
    "capabilities" -> List(P, P, I),
    "name"         -> List(P, P, P)
  )

  val PointerEvents: List[(String, List[MemoryLayout])] = List(
    "enter"  -> List(P, P, I, P, I, I),
    "leave"  -> List(P, P, I, P),
    "motion" -> List(P, P, I, I, I),
    "button" -> List(P, P, I, I, I, I),
    "axis"   -> List(P, P, I, I, I)
  )

  /** The bodies of the upcalls, which tell the seats of the window that has them. */
  final class Events(target: AtomicReference[Option[SdlWaylandSeats]]):

    private def told(event: SdlWaylandSeats => Unit): Unit =
      try target.get.foreach(event)
      catch case NonFatal(_) => ()

    def global(@unused data: Long, @unused registry: Long, name: Int, interface: Long, @unused version: Int): Unit =
      told(_.global(name, Memory.getString(interface)))

    def global_remove(@unused data: Long, @unused registry: Long, name: Int): Unit = told(_.globalRemove(name))

    def capabilities(@unused data: Long, seat: Long, capabilities: Int): Unit = told(_.capabilities(seat, capabilities))

    def name(@unused data: Long, @unused seat: Long, @unused name: Long): Unit = ()

    def enter(
      @unused data: Long,
      pointer: Long,
      @unused serial: Int,
      surface: Long,
      @unused x: Int,
      @unused y: Int
    ): Unit =
      told(_.enter(pointer, surface))

    def leave(@unused data: Long, pointer: Long, @unused serial: Int, @unused surface: Long): Unit =
      told(_.leave(pointer))

    def motion(@unused data: Long, @unused pointer: Long, @unused time: Int, @unused x: Int, @unused y: Int): Unit = ()

    def button(@unused data: Long, pointer: Long, serial: Int, @unused time: Int, button: Int, state: Int): Unit =
      told(_.button(pointer, serial, button, state))

    def axis(
      @unused data: Long,
      @unused pointer: Long,
      @unused time: Int,
      @unused axis: Int,
      @unused value: Int
    ): Unit =
      ()

  /** Listeners whose code lives as long as `arena`, which must outlast every object they are given to. */
  def in(arena: Arena): SdlWaylandListeners =
    val target = new AtomicReference(Option.empty[SdlWaylandSeats])
    val events = Events(target)
    def listener(signatures: List[(String, List[MemoryLayout])]): MemorySegment =
      val table = arena.allocate(ValueLayout.ADDRESS, signatures.size.toLong)
      signatures.zipWithIndex.foreach {
        case ((name, layouts), index) =>
          table.setAtIndex(ValueLayout.ADDRESS, index.toLong, stub(events, name, layouts, arena))
      }
      table
    SdlWaylandListeners(target, listener(RegistryEvents), listener(SeatEvents), listener(PointerEvents))

  private def stub(events: Events, name: String, layouts: List[MemoryLayout], arena: Arena): MemorySegment =
    val types: Array[Class[?]] =
      layouts.map(layout => if layout == P then java.lang.Long.TYPE else Integer.TYPE).toArray
    val handle = MethodHandles
      .lookup()
      .findVirtual(classOf[Events], name, MethodType.methodType(Void.TYPE, types))
      .bindTo(events)
    Linker.nativeLinker().upcallStub(handle, FunctionDescriptor.ofVoid(layouts*), arena)
