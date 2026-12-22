package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.config.PreferredWindowSize
import com.serenity.state.models.PointerShape
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The SDL window as the application controls it, without the native library: what it asks of SDL, and what SDL's events
  * make it tell the application.
  */
class SdlWindowControlSpec extends AnyFlatSpec with Matchers:

  private enum Asked:
    case Title(title: String)
    case Size(width: Int, height: Int)
    case Cursor(cursor: SdlLayouts.SystemCursor)
    case Raise, Hide, EndComposition

  final private class Recording extends SdlWindowCommands:
    private val seen                                        = new AtomicReference(Vector.empty[Asked])
    private def add(asked: Asked): Unit                     = { val _ = seen.updateAndGet(_ :+ asked) }
    def asked: Vector[Asked]                                = seen.get
    def setTitle(title: String): Unit                       = add(Asked.Title(title))
    def setSize(width: Int, height: Int): Unit              = add(Asked.Size(width, height))
    def setCursor(cursor: SdlLayouts.SystemCursor): Unit    = add(Asked.Cursor(cursor))
    def raise(): Unit                                       = add(Asked.Raise)
    def hide(): Unit                                        = add(Asked.Hide)
    def endComposition(): Unit                              = add(Asked.EndComposition)

  final private class Harness(val commands: Recording, val hub: SdlEventHub, val control: SdlWindowControl):
    def report(event: SdlEvent, scale: Double = 0.0): IO[Unit] = hub.publish(SdlEvent.Stamped(event, 1L), scale)
    def report(kind: SdlEvent.WindowKind, width: Int, height: Int): IO[Unit] =
      report(SdlEvent.Window(kind, width, height))

  private val cells = CellMetrics(charWidth = 10, lineHeight = 20, ascent = 15)

  private def harness: Harness =
    val commands = new Recording
    val hub      = SdlEventHub.create(GlWindowState(1600, 1200, 2.0)).unsafeRunSync()
    val control  = new SdlWindowControl(commands, logicalWidth = 800, logicalHeight = 600, scale = 2.0)
    hub.watch(control.follow)
    control.updateMetrics(cells, cells)
    new Harness(commands, hub, control)

  private def run[A](io: IO[A]): A = io.timeout(10.seconds).unsafeRunSync()

  private def counting(register: (() => Unit) => Unit): () => Int =
    val count = new AtomicReference(0)
    register { () =>
      val _ = count.updateAndGet(_ + 1)
    }
    () => count.get

  "An SDL window's control" should "set the title once however often the same one is offered" in {
    val window = harness
    List("notes", "notes", "draft").foreach(window.control.setTitle)
    window.commands.asked shouldBe Vector(Asked.Title("notes"), Asked.Title("draft"))
  }

  it should "end the run when it is closed and nothing has asked to decide" in {
    val window = harness
    run(window.report(SdlEvent.WindowKind.CloseRequested, 0, 0) *> window.control.awaitClose) shouldBe ()
  }

  it should "hand every close request to the callback, so a cancelled quit leaves it closable" in {
    val window = harness
    val asked  = counting(window.control.setOnCloseRequested)
    run(window.report(SdlEvent.WindowKind.CloseRequested, 0, 0) *> window.report(SdlEvent.Quit))
    asked() shouldBe 2
    run(window.control.awaitClose.timeout(50.millis).attempt).isLeft shouldBe true
  }

  it should "report a new size in cells of the current metrics, once" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    run(window.report(SdlEvent.WindowKind.Resized, 1000, 400))
    resized() shouldBe 1
    window.control.doResizeIfNecessary() shouldBe Some(ViewportSize(100, 20))
    window.control.doResizeIfNecessary() shouldBe None
  }

  it should "report nothing for a resize that leaves the cells as they were" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    run(window.report(SdlEvent.WindowKind.Resized, 805, 610))
    resized() shouldBe 0
    window.control.doResizeIfNecessary() shouldBe None
  }

  it should "report a resize when the display scale changes, since the frame has to be drawn again at it" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    run(window.report(SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, 0, 0), scale = 1.5))
    resized() shouldBe 1
    window.control.doResizeIfNecessary() shouldBe Some(ViewportSize(80, 30))
    window.control.detectedDeviceTextScale shouldBe 1.5
  }

  it should "never ask for text smaller than its size in points" in {
    val window = harness
    run(window.report(SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, 0, 0), scale = 0.75))
    window.control.detectedDeviceTextScale shouldBe 1.0
  }

  it should "say when it gains and loses the keyboard focus" in {
    val window = harness
    val seen   = new AtomicReference(Vector.empty[Boolean])
    window.control.setOnFocusChange { focused =>
      val _ = seen.updateAndGet(_ :+ focused)
    }
    run(
      window.report(SdlEvent.WindowKind.FocusGained, 0, 0) *> window.report(SdlEvent.WindowKind.FocusLost, 0, 0)
    )
    seen.get shouldBe Vector(true, false)
  }

  it should "keep its size in logical pixels as the size to open with next time" in {
    val window = harness
    window.control.currentPreferredWindowSize shouldBe PreferredWindowSize(800, 600)
    run(window.report(SdlEvent.WindowKind.Resized, 1000, 700))
    window.control.currentPreferredWindowSize shouldBe PreferredWindowSize(1000, 700)
  }

  it should "ask for a preferred size no smaller than the smallest the config allows" in {
    val window = harness
    window.control.resizeToPreferred(PreferredWindowSize(1200, 100))
    window.commands.asked shouldBe Vector(Asked.Size(1200, 300))
  }

  it should "show the cursor for each pointer shape, and ask only when the shape changes" in {
    val window = harness
    (PointerShape.Text :: PointerShape.values.toList).foreach(window.control.updatePointerShape)
    (PointerShape.ResizeVertical :: Nil).foreach(window.control.updatePointerShape)
    window.commands.asked shouldBe Vector(
      SdlLayouts.SystemCursor.Text,
      SdlLayouts.SystemCursor.Default,
      SdlLayouts.SystemCursor.Text,
      SdlLayouts.SystemCursor.Pointer,
      SdlLayouts.SystemCursor.EwResize,
      SdlLayouts.SystemCursor.NsResize
    ).map(Asked.Cursor(_))
  }

  it should "raise, hide and end a composition when asked" in {
    val window = harness
    window.control.bringToFront()
    window.control.endInputMethodComposition()
    window.control.hide()
    window.commands.asked shouldBe Vector(Asked.Raise, Asked.EndComposition, Asked.Hide)
  }

  it should "still publish an event, and follow the next, when a callback throws" in {
    val window = harness
    window.control.setOnFocusChange(_ => throw new IllegalStateException("boom"))
    val asked = counting(window.control.setOnCloseRequested)
    run(window.report(SdlEvent.WindowKind.FocusGained, 0, 0) *> window.report(SdlEvent.Quit))
    asked() shouldBe 1
    run(window.hub.events.take(2).compile.toList).map(_.event) should have length 2
  }
