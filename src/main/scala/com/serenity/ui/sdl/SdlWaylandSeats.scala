package com.serenity.ui.sdl

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

import cats.effect.{IO, Resource}
import cats.syntax.all.*

/** The `wl_seat`s a borderless window binds on SDL's Wayland display, beside SDL's own, and their pointers: what the
  * window needs to start a move after the press that began it, which SDL cannot do (#2380).
  *
  * The compositor's events reach it through [[SdlWaylandListeners]] on the thread that pumps SDL's events, where every
  * request is made too, so nothing here waits. It keeps the left press held over the window, by the seat and serial
  * `xdg_toplevel_move` needs; a press that is released, or a pointer that leaves, is forgotten.
  */
final private[sdl] class SdlWaylandSeats(
    requests: SdlWaylandSeats.Requests,
    registry: Long,
    surface: Long,
    toplevel: Long
):
  import SdlWaylandSeats.*

  private val seats   = new AtomicReference(Map.empty[Int, Seat])
  private val focused = new AtomicReference(Set.empty[Long])
  private val held    = new AtomicReference(Option.empty[Press])
  private val closed  = new AtomicBoolean(false)

  def global(name: Int, interface: String): Unit =
    if !closed.get && interface == SeatInterface && !seats.get.contains(name) then
      val seat = requests.bindSeat(registry, name)
      val _    = seats.updateAndGet(_.updated(name, Seat(seat, NoPointer)))

  def globalRemove(name: Int): Unit =
    seats.get.get(name).foreach { seat =>
      letPointerGo(seat)
      requests.destroy(seat.proxy)
      val _ = seats.updateAndGet(_ - name)
    }

  def capabilities(seat: Long, capabilities: Int): Unit =
    named(seat).foreach { (name, tracked) =>
      val hasPointer = (capabilities & PointerCapability) != 0
      if !closed.get && hasPointer && tracked.pointer == NoPointer then
        val _ = seats.updateAndGet(_.updated(name, tracked.copy(pointer = requests.pointer(seat))))
      else if !hasPointer && tracked.pointer != NoPointer then
        letPointerGo(tracked)
        val _ = seats.updateAndGet(_.updated(name, tracked.copy(pointer = NoPointer)))
    }

  def enter(pointer: Long, entered: Long): Unit =
    if entered == surface then
      val _ = focused.updateAndGet(_ + pointer)

  def leave(pointer: Long): Unit =
    val _ = focused.updateAndGet(_ - pointer)
    forgetPressOf(pointer)

  def button(pointer: Long, serial: Int, button: Int, state: Int): Unit =
    if button == LeftButton && focused.get.contains(pointer) then
      if state == Pressed then held.set(seatWith(pointer).map(Press(_, pointer, serial)))
      else forgetPressOf(pointer)

  /** How many seats the window has bound. */
  def seatCount: Int = seats.get.size

  /** Whether a left press is held over the window that a move could start from. */
  def holdsPress: Boolean = held.get.isDefined

  /** Whether a seat has a pointer this window follows, so that it can move itself after a press. */
  def canMove: Boolean = seats.get.values.exists(_.pointer != NoPointer)

  /** Starts a move with the left press still held over the window, if there is one, and says whether it did. */
  def beginMove(): Boolean =
    held.getAndSet(None) match
      case Some(press) if !closed.get =>
        requests.move(toplevel, press.seat, press.serial)
        true
      case _ => false

  /** Lets every object go, before SDL lets its window go; nothing is asked afterwards. */
  def close(): Unit =
    if !closed.getAndSet(true) then
      seats.getAndSet(Map.empty).values.foreach { seat =>
        letPointerGo(seat)
        requests.destroy(seat.proxy)
      }
      requests.destroy(registry)

  private def named(seat: Long): Option[(Int, Seat)] = seats.get.find((_, tracked) => tracked.proxy == seat)

  private def seatWith(pointer: Long): Option[Long] = seats.get.values.find(_.pointer == pointer).map(_.proxy)

  private def letPointerGo(seat: Seat): Unit =
    if seat.pointer != NoPointer then
      val _ = focused.updateAndGet(_ - seat.pointer)
      forgetPressOf(seat.pointer)
      requests.destroy(seat.pointer)

  private def forgetPressOf(pointer: Long): Unit =
    val _ = held.updateAndGet(_.filterNot(_.pointer == pointer))

private[sdl] object SdlWaylandSeats:

  /** The seats of `window` while it is open, when SDL drives it on Wayland, and `None` on any other driver. They are
    * let go on the SDL thread before the window is, so no event of theirs arrives after.
    */
  def of(window: SdlGlWindow): Resource[IO, Either[SdlError, Option[SdlWaylandSeats]]] =
    Resource.make(window.onSdlThread(sdl => bound(sdl, window.handle)))(opened =>
      opened.toOption.flatten.traverse_(seats =>
        window.onSdlThread { sdl =>
          sdl.waylandListeners.tell(None)
          seats.close()
        }
      )
    )

  // The registry's globals, then each seat's capabilities, arrive as SDL pumps events: nothing here waits for them.
  private def bound(sdl: Sdl, window: SdlWindow): Either[SdlError, Option[SdlWaylandSeats]] =
    sdl
      .waylandWindow(window)
      .traverse(handles =>
        sdl.wayland.map { wayland =>
          val listeners = sdl.waylandListeners
          val registry  = wayland.registry(handles.display)
          val seats     = SdlWaylandSeats(listeners.requests(wayland), registry, handles.surface, handles.toplevel)
          listeners.tell(Some(seats))
          val _ = wayland.addListener(registry, listeners.registry)
          seats
        }
      )

  /** What the seats ask of the compositor; [[SdlWaylandListeners]] attaches its listeners to what they bind. */
  trait Requests:
    def bindSeat(registry: Long, name: Int): Long
    def pointer(seat: Long): Long
    def destroy(proxy: Long): Unit
    def move(toplevel: Long, seat: Long, serial: Int): Unit

  val SeatInterface = "wl_seat"

  /** `WL_SEAT_CAPABILITY_POINTER`. */
  val PointerCapability = 1

  /** `BTN_LEFT` from linux/input-event-codes.h, as wl_pointer reports buttons. */
  val LeftButton = 0x110

  /** `WL_POINTER_BUTTON_STATE_PRESSED` and `_RELEASED`. */
  val Pressed  = 1
  val Released = 0

  private val NoPointer = 0L

  final private case class Seat(proxy: Long, pointer: Long)
  final private case class Press(seat: Long, pointer: Long, serial: Int)
