package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicReference

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The seats a borderless window binds beside SDL's on Wayland, followed through the events the compositor sends, so
  * that a move can be started with the serial of the press that is still held.
  */
class SdlWaylandSeatsSpec extends AnyFlatSpec with Matchers:
  import SdlWaylandSeatsSpec.*

  private val Registry = 0x1000L
  private val Surface  = 0x2000L
  private val Toplevel = 0x3000L
  private val Other    = 0x4000L

  private def seats: (Requests, SdlWaylandSeats) =
    val requests = Requests()
    (requests, SdlWaylandSeats(requests, Registry, Surface, Toplevel))

  /** One seat bound, with its pointer, over the window. */
  private def pointing: (Requests, SdlWaylandSeats) =
    val (requests, tracked) = seats
    tracked.global(7, "wl_seat")
    tracked.capabilities(seatOf(7), SdlWaylandSeats.PointerCapability)
    tracked.enter(pointerOf(seatOf(7)), Surface)
    (requests, tracked)

  "The seats of a borderless window" should "bind each wl_seat the registry offers, and nothing else" in {
    val (requests, tracked) = seats
    tracked.global(3, "wl_compositor")
    tracked.global(7, "wl_seat")
    tracked.global(7, "wl_seat")
    tracked.global(9, "wl_seat")
    requests.made shouldBe Vector(Made.BindSeat(7), Made.BindSeat(9))
  }

  they should "take a seat's pointer once it has one, and not move the window before that" in {
    val (requests, tracked) = seats
    tracked.global(7, "wl_seat")
    tracked.capabilities(seatOf(7), 0)
    tracked.canMove shouldBe false
    tracked.capabilities(seatOf(7), SdlWaylandSeats.PointerCapability | 2)
    tracked.capabilities(seatOf(7), SdlWaylandSeats.PointerCapability)
    requests.made shouldBe Vector(Made.BindSeat(7), Made.Pointer(seatOf(7)))
    tracked.canMove shouldBe true
  }

  they should "move the window with the seat and serial of the left press still held over it, once" in {
    val (requests, tracked) = pointing
    tracked.button(pointerOf(seatOf(7)), 42, SdlWaylandSeats.LeftButton, SdlWaylandSeats.Pressed)
    tracked.beginMove() shouldBe true
    tracked.beginMove() shouldBe false
    requests.made.last shouldBe Made.Move(Toplevel, seatOf(7), 42)
  }

  they should "not move the window for a press it released, a press of another button, or a press elsewhere" in {
    val (requests, tracked) = pointing
    val pointer             = pointerOf(seatOf(7))
    tracked.button(pointer, 1, SdlWaylandSeats.LeftButton, SdlWaylandSeats.Pressed)
    tracked.button(pointer, 2, SdlWaylandSeats.LeftButton, SdlWaylandSeats.Released)
    tracked.beginMove() shouldBe false
    tracked.button(pointer, 3, SdlWaylandSeats.LeftButton + 1, SdlWaylandSeats.Pressed)
    tracked.beginMove() shouldBe false
    tracked.leave(pointer)
    tracked.enter(pointer, Other)
    tracked.button(pointer, 5, SdlWaylandSeats.LeftButton, SdlWaylandSeats.Pressed)
    tracked.beginMove() shouldBe false
    requests.made.collect { case move: Made.Move => move } shouldBe empty
  }

  they should "forget a press once the pointer leaves the window" in {
    val (_, tracked) = pointing
    tracked.button(pointerOf(seatOf(7)), 42, SdlWaylandSeats.LeftButton, SdlWaylandSeats.Pressed)
    tracked.leave(pointerOf(seatOf(7)))
    tracked.beginMove() shouldBe false
  }

  they should "let a seat's pointer go when the seat loses it, and take a new one when it comes back" in {
    val (requests, tracked) = pointing
    tracked.button(pointerOf(seatOf(7)), 42, SdlWaylandSeats.LeftButton, SdlWaylandSeats.Pressed)
    tracked.capabilities(seatOf(7), 0)
    tracked.canMove shouldBe false
    tracked.beginMove() shouldBe false
    tracked.capabilities(seatOf(7), SdlWaylandSeats.PointerCapability)
    requests.made.drop(2) shouldBe
      Vector(Made.Destroy(pointerOf(seatOf(7))), Made.Pointer(seatOf(7)))
  }

  they should "let a seat go, with its pointer, when the compositor removes it" in {
    val (requests, tracked) = pointing
    tracked.globalRemove(3)
    tracked.globalRemove(7)
    tracked.canMove shouldBe false
    requests.made.drop(2) shouldBe Vector(Made.Destroy(pointerOf(seatOf(7))), Made.Destroy(seatOf(7)))
  }

  they should "let every object go when the window closes, and ask nothing after" in {
    val (requests, tracked) = pointing
    tracked.global(9, "wl_seat")
    tracked.close()
    tracked.global(11, "wl_seat")
    tracked.capabilities(seatOf(9), SdlWaylandSeats.PointerCapability)
    requests.made.drop(3).toSet shouldBe
      Set(Made.Destroy(pointerOf(seatOf(7))), Made.Destroy(seatOf(7)), Made.Destroy(seatOf(9)), Made.Destroy(Registry))
    requests.made.last shouldBe Made.Destroy(Registry)
  }

object SdlWaylandSeatsSpec:

  enum Made:
    case BindSeat(name: Int)
    case Pointer(seat: Long)
    case Destroy(proxy: Long)
    case Move(toplevel: Long, seat: Long, serial: Int)

  def seatOf(name: Int): Long     = 0x10000L + name
  def pointerOf(seat: Long): Long = seat + 0x100000L

  final class Requests extends SdlWaylandSeats.Requests:
    private val seen       = new AtomicReference(Vector.empty[Made])
    def made: Vector[Made] = seen.get
    private def add(made: Made): Unit =
      val _ = seen.updateAndGet(_ :+ made)

    def bindSeat(registry: Long, name: Int): Long =
      add(Made.BindSeat(name))
      seatOf(name)

    def pointer(seat: Long): Long =
      add(Made.Pointer(seat))
      pointerOf(seat)

    def destroy(proxy: Long): Unit                          = add(Made.Destroy(proxy))
    def move(toplevel: Long, seat: Long, serial: Int): Unit = add(Made.Move(toplevel, seat, serial))
