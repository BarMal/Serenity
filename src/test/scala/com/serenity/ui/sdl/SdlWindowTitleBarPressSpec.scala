package com.serenity.ui.sdl

import scala.concurrent.duration.*

import cats.syntax.all.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A press on a drawn title bar: a drag from it moves the window, and a double click maximizes or restores it. On
  * Wayland the window does both itself, as SDL passes the press on; on X11 SDL moves it and says so for each press.
  */
class SdlWindowTitleBarPressSpec extends AnyFlatSpec with Matchers:
  import SdlWindowControlFixture.*

  // An 800 x 600 window with a 30-unit title bar and its controls at the right end.
  private def regions(moves: ChromeRegions.MoveBy) =
    ChromeRegions(800, 600, IArray(SdlRect(0, 0, 800, 30)), IArray(SdlRect(700, 0, 100, 30)), 6, moves)

  /** A window that moves itself, with seats to do it with. */
  private def movingItself: (Harness, SdlWaylandSeats) =
    val window = harness
    val seats  = SdlWaylandSeats(SdlWaylandSeatsSpec.Requests(), 1L, 2L, 3L)
    window.control.moveWith(seats)
    window.control.publishChrome(regions(ChromeRegions.MoveBy.Application))
    (window, seats)

  private def press(x: Float, y: Float, clicks: Int = 1) =
    SdlEvent.MouseButton(true, SdlLayouts.ButtonLeft, clicks, x, y)
  private def release(x: Float, y: Float) = SdlEvent.MouseButton(false, SdlLayouts.ButtonLeft, 1, x, y)
  private def motion(x: Float, y: Float)  = SdlEvent.MouseMotion(x, y, 0f, 0f)

  private def reported(window: Harness, events: SdlEvent*): Unit = settled(events.toList.traverse_(window.report(_)))

  "A borderless window" should "move itself through the seats it was given, and say it can once one has a pointer" in {
    val window   = harness
    val requests = SdlWaylandSeatsSpec.Requests()
    val seats    = SdlWaylandSeats(requests, 1L, 2L, 3L)
    window.control.beginMove()
    window.control.movesItself shouldBe false
    window.control.moveWith(seats)
    window.control.movesItself shouldBe false
    seats.global(7, SdlWaylandSeats.SeatInterface)
    seats.capabilities(SdlWaylandSeatsSpec.seatOf(7), SdlWaylandSeats.PointerCapability)
    window.control.movesItself shouldBe true
    window.control.beginMove()
    window.commands.asked shouldBe Vector(Asked.BeginMove(seats))
  }

  "A drag from a title bar the window moves itself from" should "move it once the pointer has gone 4 pixels, not 3" in
    List((403f, 15f, 404f, 15f), (400f, 18f, 400f, 19f), (397f, 15f, 396f, 15f)).foreach { (nearX, nearY, farX, farY) =>
      val (window, seats) = movingItself
      reported(window, press(400, 15), motion(nearX, nearY))
      withClue(s"at ($nearX, $nearY)")(window.commands.asked shouldBe empty)
      reported(window, motion(farX, farY), motion(600, 300))
      withClue(s"at ($farX, $farY)")(window.commands.asked shouldBe Vector(Asked.BeginMove(seats)))
    }

  it should "go 4 of the window's units at its scale" in {
    val window = onX11
    val seats  = SdlWaylandSeats(SdlWaylandSeatsSpec.Requests(), 1L, 2L, 3L)
    window.control.moveWith(seats)
    window.control.publishChrome(regions(ChromeRegions.MoveBy.Application))
    reported(window, press(400, 15), motion(407, 15))
    window.commands.asked shouldBe empty
    reported(window, motion(408, 15))
    window.commands.asked shouldBe Vector(Asked.BeginMove(seats))
  }

  it should "not move it for a press that was released, or that was on a control, an edge or below the bar" in {
    val (window, _) = movingItself
    reported(window, press(400, 15), release(400, 15), motion(450, 15))
    reported(window, press(750, 15), motion(600, 15))
    reported(window, press(400, 2), motion(450, 50))
    reported(window, press(400, 100), motion(450, 150))
    window.commands.asked shouldBe empty
  }

  it should "maximize it on a double click, and restore it on the next, without moving it" in {
    val (window, _) = movingItself
    reported(window, press(400, 15), release(400, 15), press(400, 15, clicks = 2), motion(450, 15))
    settled(window.report(SdlEvent.WindowKind.Maximized, 0, 0))
    reported(window, release(450, 15), press(400, 15), release(400, 15), press(400, 15, clicks = 2))
    window.commands.asked shouldBe Vector(Asked.Maximize, Asked.Restore)
  }

  "A title bar SDL moves the window from" should "leave the drag to SDL" in {
    val window = harness
    window.control.publishChrome(regions(ChromeRegions.MoveBy.Sdl))
    reported(window, press(400, 15), motion(450, 15), press(400, 15, clicks = 2))
    window.commands.asked shouldBe empty
  }

  /** SDL's word that it moved the window from where the pointer last was, `after` the one before. */
  private def movedBySdl(window: Harness, x: Float, y: Float, after: FiniteDuration): Unit =
    window.clock.addAndGet(after.toNanos)
    reported(window, motion(x, y), SdlEvent.Window(SdlEvent.WindowKind.HitTest, 0, 0))

  it should "maximize the window when SDL moves it twice within SDL's double-click time and radius" in {
    val window = harness
    window.control.publishChrome(regions(ChromeRegions.MoveBy.Sdl))
    movedBySdl(window, 400, 15, 0.millis)
    movedBySdl(window, 432, 25, 499.millis)
    window.commands.asked shouldBe Vector(Asked.Maximize)
    movedBySdl(window, 432, 25, 100.millis)
    window.commands.asked shouldBe Vector(Asked.Maximize)
  }

  it should "not maximize it for two moves too far apart, in time or in place, or for a resize" in {
    val window = harness
    window.control.publishChrome(regions(ChromeRegions.MoveBy.Sdl))
    movedBySdl(window, 400, 15, 0.millis)
    movedBySdl(window, 400, 15, 500.millis)
    movedBySdl(window, 433, 15, 100.millis)
    movedBySdl(window, 400, 2, 100.millis)
    movedBySdl(window, 400, 3, 100.millis)
    window.commands.asked shouldBe empty
  }

  "SDL's double click" should "be its own time and radius, as its hints set them" in {
    SdlDoubleClick.from(Map.empty.get) shouldBe SdlDoubleClick(500, 32)
    SdlDoubleClick.from(Map(SdlDoubleClick.TimeHint -> "250", SdlDoubleClick.RadiusHint -> "8").get) shouldBe
      SdlDoubleClick(250, 8)
    SdlDoubleClick.from(Map(SdlDoubleClick.TimeHint -> "soon", SdlDoubleClick.RadiusHint -> "").get) shouldBe
      SdlDoubleClick(500, 32)
  }
