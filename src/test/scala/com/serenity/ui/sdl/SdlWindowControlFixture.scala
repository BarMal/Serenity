package com.serenity.ui.sdl

import java.util.concurrent.atomic.{AtomicLong, AtomicReference}

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.ui.layout.CellMetrics

/** An SDL window's control over a recording of what it asks of SDL, fed events as SDL's thread would feed them. */
object SdlWindowControlFixture:

  enum Asked:
    case Title(title: String)
    case Size(width: Int, height: Int)
    case MinimumSize(width: Int, height: Int)
    case Cursor(cursor: SdlLayouts.SystemCursor)
    case TextInputAt(area: SdlRect)
    case FullScreen(on: Boolean)
    case Icon(icon: SdlIcon)
    case SystemMenu(x: Int, y: Int)
    case BeginMove(seats: SdlWaylandSeats)
    case Raise, Hide, EndComposition, Bounds, Minimize, Maximize, Restore

  final class Recording extends SdlWindowCommands:
    val seen = new AtomicReference(Vector.empty[Asked])
    def add(asked: Asked): Unit =
      val _ = seen.updateAndGet(_ :+ asked)
    def asked: Vector[Asked]                             = seen.get
    def setTitle(title: String): Unit                    = add(Asked.Title(title))
    def setSize(width: Int, height: Int): Unit           = add(Asked.Size(width, height))
    def setMinimumSize(width: Int, height: Int): Unit    = add(Asked.MinimumSize(width, height))
    def setCursor(cursor: SdlLayouts.SystemCursor): Unit = add(Asked.Cursor(cursor))
    def raise(): Unit                                    = add(Asked.Raise)
    def hide(): Unit                                     = add(Asked.Hide)
    def endComposition(): Unit                           = add(Asked.EndComposition)
    def setTextInputArea(area: SdlRect): Unit            = add(Asked.TextInputAt(area))
    def setFullScreen(on: Boolean): Unit                 = add(Asked.FullScreen(on))
    def minimize(): Unit                                 = add(Asked.Minimize)
    def maximize(): Unit                                 = add(Asked.Maximize)
    def restore(): Unit                                  = add(Asked.Restore)
    def showSystemMenu(x: Int, y: Int): Unit             = add(Asked.SystemMenu(x, y))
    def beginMove(seats: SdlWaylandSeats): Unit          = add(Asked.BeginMove(seats))
    val iconAnswer                                       = new AtomicReference(Option.empty[Either[SdlError, Unit]])

    def setIcon(icon: SdlIcon, answered: Either[SdlError, Unit] => Unit): Unit =
      add(Asked.Icon(icon))
      iconAnswer.get.foreach(answered)

    val bounds = new AtomicReference(Placed)

    def readBounds(deliver: WindowBounds => Unit): Unit =
      add(Asked.Bounds)
      deliver(bounds.get)

  final class Harness(
      val commands: Recording,
      val hub: SdlEventHub,
      val control: SdlWindowControl,
      val clock: AtomicLong
  ):
    def report(event: SdlEvent, scale: Double = 0.0): IO[Unit] = hub.publish(SdlEvent.Stamped(event, 1L), scale)
    def report(kind: SdlEvent.WindowKind, width: Int, height: Int): IO[Unit] =
      report(SdlEvent.Window(kind, width, height))

  val cells = CellMetrics(charWidth = 10, lineHeight = 20, ascent = 15)

  val Placed = WindowBounds(outer = SdlRect(96, 76, 808, 632), inner = SdlRect(100, 100, 800, 600))
  val Moved  = WindowBounds(outer = SdlRect(196, 76, 808, 632), inner = SdlRect(200, 100, 800, 600))

  def harness: Harness = harness(SdlWindowControl.Extent(800, 600, 1600, 1200), WindowUnits.of(None, _))

  /** A window of 1600x1200 pixels on a desktop at 2x whose windows are sized in pixels. */
  def onX11: Harness =
    harness(SdlWindowControl.Extent(1600, 1200, 1600, 1200, WindowUnits(2.0)), WindowUnits.of(Some("x11"), _))

  def harness(extent: SdlWindowControl.Extent, unitsAt: Double => WindowUnits): Harness =
    val commands = new Recording
    val hub      = SdlEventHub.create(GlWindowState(1600, 1200, 2.0)).unsafeRunSync()
    val clock    = new AtomicLong(0L)
    val control = new SdlWindowControl(
      commands,
      cells,
      extent,
      drawnWith = "driver=none",
      unitsAt,
      doubleClick = SdlDoubleClick(timeMillis = 500, radius = 32),
      clockNanos = () => clock.get
    )
    hub.watch(control.follow)
    new Harness(commands, hub, control, clock)

  def settled[A](io: IO[A]): A = io.timeout(10.seconds).unsafeRunSync()
