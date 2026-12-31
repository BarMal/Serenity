package com.serenity.ui.sdl

import java.nio.file.Path
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.config.PreferredWindowSize
import com.serenity.input.FileDropHandler
import com.serenity.state.models.{FullScreenRequest, PointerShape}
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, PixelRect, ViewportSize}
import com.serenity.ui.renderer.{DevicePixels, ScreenIdentity}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The SDL window as the application controls it, without the native library: what it asks of SDL, and what SDL's
  * events make it tell the application.
  */
class SdlWindowControlSpec extends AnyFlatSpec with Matchers:
  import SdlWindowControlFixture.*

  /** The id SDL gave the window; a drop with [[SdlEvent.NoWindow]] is the desktop asking the application to open files.
    */
  private val OnWindow = 3

  private def counting(register: (() => Unit) => Unit): () => Int =
    val count = new AtomicReference(0)
    register { () =>
      val _ = count.updateAndGet(_ + 1)
    }
    () => count.get

  /** The batches of paths a window took, and what it was told each drag offers. */
  final private class Drops(control: SdlWindowControl):
    private val taken   = new AtomicReference(Vector.empty[List[Path]])
    private val offered = new AtomicReference(Vector.empty[String])
    control.installFileDrop(
      FileDropHandler(
        paths =>
          val _ = taken.updateAndGet(_ :+ paths)
        ,
        description =>
          val _ = offered.updateAndGet(_ :+ description)
      )
    )
    def batches: Vector[List[Path]] = taken.get
    def logged: Vector[String]      = offered.get

  "Files dropped on an SDL window" should "be handed over together, in order, once the drop is complete" in {
    val window = harness
    val drops  = Drops(window.control)
    val files  = List(SdlEvent.DropFile(OnWindow, "/tmp/one.md"), SdlEvent.DropFile(OnWindow, "/tmp/two words.md"))

    settled((SdlEvent.DropBegin(OnWindow) :: files).traverse_(window.report(_)))
    drops.batches shouldBe empty
    settled(window.report(SdlEvent.DropComplete(OnWindow)))
    drops.batches shouldBe Vector(List(Path.of("/tmp/one.md"), Path.of("/tmp/two words.md")))
    drops.logged shouldBe Vector(
      "A drag came over the window; SDL does not say what it offers",
      "Drop ended with 2 files: /tmp/one.md, /tmp/two words.md"
    )
  }

  they should "start afresh with each drop" in {
    val window = harness
    val drops  = Drops(window.control)
    def drop(path: String) =
      List(SdlEvent.DropBegin(OnWindow), SdlEvent.DropFile(OnWindow, path), SdlEvent.DropComplete(OnWindow))
        .traverse_(window.report(_))

    settled(drop("/tmp/one.md") *> drop("/tmp/two.md"))
    drops.batches shouldBe Vector(List(Path.of("/tmp/one.md")), List(Path.of("/tmp/two.md")))
  }

  they should "be nothing for a drag that only crossed the window" in {
    val window = harness
    val drops  = Drops(window.control)

    settled(window.report(SdlEvent.DropBegin(OnWindow)) *> window.report(SdlEvent.DropComplete(OnWindow)))
    drops.batches shouldBe empty
  }

  they should "leave out a name that is no path, and keep the rest" in {
    val window = harness
    val drops  = Drops(window.control)
    val events =
      List(
        SdlEvent.DropBegin(OnWindow),
        SdlEvent.DropFile(OnWindow, "bad\u0000name"),
        SdlEvent.DropFile(OnWindow, "/tmp/one.md"),
        SdlEvent.DropComplete(OnWindow)
      )

    settled(events.traverse_(window.report(_)))
    drops.batches shouldBe Vector(List(Path.of("/tmp/one.md")))
  }

  they should "be ignored by a window nobody gave a handler" in {
    val window = harness
    noException should be thrownBy
      settled(
        List(SdlEvent.DropBegin(OnWindow), SdlEvent.DropFile(OnWindow, "/tmp/one.md"), SdlEvent.DropComplete(OnWindow))
          .traverse_(window.report(_))
      )
  }

  "Files the desktop asks the application to open" should "go to the desktop's opens, not to the window" in {
    val window  = harness
    val drops   = Drops(window.control)
    val desktop = new AtomicReference(Vector.empty[List[Path]])
    window.control.installDesktopOpens(paths =>
      val _ = desktop.updateAndGet(_ :+ paths)
    )
    val open = List(
      SdlEvent.DropFile(SdlEvent.NoWindow, "/Users/me/a.md"),
      SdlEvent.DropFile(SdlEvent.NoWindow, "/Users/me/b.md"),
      SdlEvent.DropComplete(SdlEvent.NoWindow)
    )

    settled(open.traverse_(window.report(_)))
    desktop.get shouldBe Vector(List(Path.of("/Users/me/a.md"), Path.of("/Users/me/b.md")))
    drops.batches shouldBe empty
    drops.logged shouldBe empty
  }

  they should "leave the files of a drag on the window as they were" in {
    val window  = harness
    val drops   = Drops(window.control)
    val desktop = new AtomicReference(Vector.empty[List[Path]])
    window.control.installDesktopOpens(paths =>
      val _ = desktop.updateAndGet(_ :+ paths)
    )
    val interleaved = List(
      SdlEvent.DropBegin(OnWindow),
      SdlEvent.DropFile(OnWindow, "/tmp/dragged.md"),
      SdlEvent.DropBegin(SdlEvent.NoWindow),
      SdlEvent.DropFile(SdlEvent.NoWindow, "/Users/me/opened.md"),
      SdlEvent.DropComplete(SdlEvent.NoWindow),
      SdlEvent.DropFile(OnWindow, "/tmp/also dragged.md"),
      SdlEvent.DropComplete(OnWindow)
    )

    settled(interleaved.traverse_(window.report(_)))
    desktop.get shouldBe Vector(List(Path.of("/Users/me/opened.md")))
    drops.batches shouldBe Vector(List(Path.of("/tmp/dragged.md"), Path.of("/tmp/also dragged.md")))
    drops.logged shouldBe Vector(
      "A drag came over the window; SDL does not say what it offers",
      "Drop ended with 2 files: /tmp/dragged.md, /tmp/also dragged.md"
    )
  }

  they should "be ignored when nobody takes the desktop's opens" in {
    val window = harness
    val drops  = Drops(window.control)
    noException should be thrownBy settled(
      List(SdlEvent.DropFile(SdlEvent.NoWindow, "/Users/me/a.md"), SdlEvent.DropComplete(SdlEvent.NoWindow))
        .traverse_(window.report(_))
    )
    drops.batches shouldBe empty
  }

  "An SDL window's control" should "set the title once however often the same one is offered" in {
    val window = harness
    List("notes", "notes", "draft").foreach(window.control.setTitle)
    window.commands.asked shouldBe Vector(Asked.Title("notes"), Asked.Title("draft"))
  }

  it should "end the run when it is closed and nothing has asked to decide" in {
    val window = harness
    settled(window.report(SdlEvent.WindowKind.CloseRequested, 0, 0) *> window.control.awaitClose) shouldBe ()
  }

  it should "hand every close request to the callback, so a cancelled quit leaves it closable" in {
    val window = harness
    val asked  = counting(window.control.setOnCloseRequested)
    settled(window.report(SdlEvent.WindowKind.CloseRequested, 0, 0) *> window.report(SdlEvent.Quit))
    asked() shouldBe 2
    settled(window.control.awaitClose.timeout(50.millis).attempt).isLeft shouldBe true
  }

  it should "report a new size in cells of the current metrics, once" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    settled(window.report(SdlEvent.WindowKind.Resized, 1000, 400))
    resized() shouldBe 1
    window.control.doResizeIfNecessary() shouldBe Some(ViewportSize(100, 20))
    window.control.doResizeIfNecessary() shouldBe None
  }

  it should "report a resize that leaves the cells as they were, since the frame has to cover the new pixels" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    settled(window.report(SdlEvent.WindowKind.Resized, 805, 610))
    resized() shouldBe 1
    window.control.doResizeIfNecessary() shouldBe Some(ViewportSize(80, 30))
  }

  it should "report the window's new pixels, which SDL gives after its new size" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    settled(window.report(SdlEvent.WindowKind.PixelSizeChanged, 1200, 900))
    resized() shouldBe 1
    window.control.doResizeIfNecessary() shouldBe Some(ViewportSize(80, 30))
  }

  it should "report nothing for a size it already has" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    settled(
      window.report(SdlEvent.WindowKind.Resized, 800, 600) *>
        window.report(SdlEvent.WindowKind.PixelSizeChanged, 1600, 1200)
    )
    resized() shouldBe 0
    window.control.doResizeIfNecessary() shouldBe None
  }

  it should "report the cells the window holds when the font changes" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    val larger  = CellMetrics(charWidth = 20, lineHeight = 40, ascent = 30)
    window.control.updateMetrics(larger, larger)
    resized() shouldBe 1
    window.control.doResizeIfNecessary() shouldBe Some(ViewportSize(40, 15))
    window.control.surface.metrics shouldBe larger
  }

  it should "report a resize when the display scale changes, since the frame has to be drawn again at it" in {
    val window  = harness
    val resized = counting(window.control.setOnResize)
    settled(window.report(SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, 0, 0), scale = 1.5))
    resized() shouldBe 1
    window.control.doResizeIfNecessary() shouldBe Some(ViewportSize(80, 30))
  }

  it should "say when it gains and loses the keyboard focus" in {
    val window = harness
    val seen   = new AtomicReference(Vector.empty[Boolean])
    window.control.setOnFocusChange { focused =>
      val _ = seen.updateAndGet(_ :+ focused)
    }
    settled(
      window.report(SdlEvent.WindowKind.FocusGained, 0, 0) *> window.report(SdlEvent.WindowKind.FocusLost, 0, 0)
    )
    seen.get shouldBe Vector(true, false)
  }

  it should "keep its size in logical pixels as the size to open with next time" in {
    val window = harness
    window.control.currentPreferredWindowSize shouldBe PreferredWindowSize(800, 600)
    settled(window.report(SdlEvent.WindowKind.Resized, 1000, 700))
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

  it should "say where the text being typed is, once for each place, so candidates open beside it" in {
    val window = harness
    List(PixelRect(10, 20, 2, 16), PixelRect(10, 20, 2, 16), PixelRect(18, 20, 2, 16))
      .foreach(window.control.textInputAt)
    window.commands.asked shouldBe
      Vector(Asked.TextInputAt(SdlRect(10, 20, 2, 16)), Asked.TextInputAt(SdlRect(18, 20, 2, 16)))
  }

  it should "still publish an event, and follow the next, when a callback throws" in {
    val window = harness
    window.control.setOnFocusChange(_ => throw new IllegalStateException("boom"))
    val asked = counting(window.control.setOnCloseRequested)
    settled(window.report(SdlEvent.WindowKind.FocusGained, 0, 0) *> window.report(SdlEvent.Quit))
    asked() shouldBe 1
    settled(window.hub.events.take(2).compile.toList).map(_.event) should have length 2
  }

  it should "tell each focus observer, as well as the application, when it gains and loses the focus" in {
    val window   = harness
    val app      = new AtomicReference(Vector.empty[Boolean])
    val observed = new AtomicReference(Vector.empty[(String, Boolean)])
    window.control.setOnFocusChange { focused =>
      val _ = app.updateAndGet(_ :+ focused)
    }
    List("accessibility", "other").foreach(name =>
      window.control.observeFocus { focused =>
        val _ = observed.updateAndGet(_ :+ (name -> focused))
      }
    )
    settled(
      window.report(SdlEvent.WindowKind.FocusGained, 0, 0) *> window.report(SdlEvent.WindowKind.FocusLost, 0, 0)
    )
    app.get shouldBe Vector(true, false)
    observed.get shouldBe Vector("accessibility" -> true, "other" -> true, "accessibility" -> false, "other" -> false)
  }

  it should "still tell the other focus observers when one throws" in {
    val window   = harness
    val observed = new AtomicReference(Vector.empty[Boolean])
    window.control.setOnFocusChange(_ => throw new IllegalStateException("boom"))
    window.control.observeFocus(_ => throw new IllegalStateException("boom too"))
    window.control.observeFocus { focused =>
      val _ = observed.updateAndGet(_ :+ focused)
    }
    settled(window.report(SdlEvent.WindowKind.FocusGained, 0, 0))
    observed.get shouldBe Vector(true)
  }

  "An SDL window's place on the screen" should "be read for a new observer at once" in {
    val window = harness
    val seen   = new AtomicReference(Vector.empty[WindowBounds])
    window.control.observeBounds { bounds =>
      val _ = seen.updateAndGet(_ :+ bounds)
    }
    window.commands.asked shouldBe Vector(Asked.Bounds)
    seen.get shouldBe Vector(Placed)
  }

  it should "be read again, for every observer, when the window is shown, moves, is resized or changes scale or full screen" in {
    val window = harness
    val seen   = new AtomicReference(Vector.empty[(String, WindowBounds)])
    List("accessibility", "other").foreach(name =>
      window.control.observeBounds { bounds =>
        val _ = seen.updateAndGet(_ :+ (name -> bounds))
      }
    )
    window.commands.bounds.set(Moved)
    val placing = List(
      SdlEvent.Window(SdlEvent.WindowKind.Shown, 0, 0),
      SdlEvent.Window(SdlEvent.WindowKind.Moved, 200, 100),
      SdlEvent.Window(SdlEvent.WindowKind.Resized, 800, 600),
      SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, 0, 0),
      SdlEvent.Window(SdlEvent.WindowKind.EnterFullScreen, 0, 0),
      SdlEvent.Window(SdlEvent.WindowKind.LeaveFullScreen, 0, 0)
    )
    settled(placing.traverse_(window.report(_, scale = 1.0)))
    window.commands.asked.count(_ == Asked.Bounds) shouldBe 2 + placing.size
    seen.get.drop(2) shouldBe Vector.fill(placing.size)(Vector("accessibility" -> Moved, "other" -> Moved)).flatten
  }

  it should "not be asked of SDL while nobody observes it" in {
    val window = harness
    settled(
      window.report(SdlEvent.WindowKind.Moved, 200, 100) *> window.report(SdlEvent.WindowKind.Resized, 900, 700)
    )
    window.commands.asked shouldBe empty
  }

  it should "not be read for a focus change, a pixel size change or a close request" in {
    val window = harness
    window.control.observeBounds(_ => ())
    settled(
      List(
        SdlEvent.Window(SdlEvent.WindowKind.FocusGained, 0, 0),
        SdlEvent.Window(SdlEvent.WindowKind.PixelSizeChanged, 1600, 1200),
        SdlEvent.Window(SdlEvent.WindowKind.MouseEnter, 0, 0)
      ).traverse_(window.report(_))
    )
    window.commands.asked shouldBe Vector(Asked.Bounds)
  }

  "An SDL window's maximised state" should "follow what SDL says, a minimise leaving it as it was" in {
    val window = harness
    window.control.isMaximized shouldBe false
    settled(window.report(SdlEvent.WindowKind.Maximized, 0, 0))
    window.control.isMaximized shouldBe true
    settled(window.report(SdlEvent.WindowKind.Minimized, 0, 0))
    window.control.isMaximized shouldBe true
    settled(window.report(SdlEvent.WindowKind.Restored, 0, 0))
    window.control.isMaximized shouldBe false
    window.commands.asked shouldBe empty
  }

  it should "tell its observers when it changes, and only then, one that throws not stopping the rest" in {
    val window = harness
    val told   = new java.util.concurrent.atomic.AtomicInteger(0)
    window.control.observeMaximized(() => throw new IllegalStateException("boom"))
    window.control.observeMaximized(() =>
      val _ = told.incrementAndGet()
    )
    settled(
      List(
        SdlEvent.WindowKind.Maximized,
        SdlEvent.WindowKind.Maximized,
        SdlEvent.WindowKind.Minimized,
        SdlEvent.WindowKind.Restored,
        SdlEvent.WindowKind.Restored
      ).map(SdlEvent.Window(_, 0, 0)).traverse_(window.report(_))
    )
    told.get shouldBe 2
  }

  it should "be minimised through SDL, and maximised or restored as it is now" in {
    val window = harness
    window.control.minimizeWindow()
    window.control.toggleMaximizedWindow()
    settled(window.report(SdlEvent.WindowKind.Maximized, 0, 0))
    window.control.toggleMaximizedWindow()
    window.commands.asked shouldBe Vector(Asked.Minimize, Asked.Maximize, Asked.Restore)
  }

  "A borderless SDL window" should "open the window system's menu on a right press where it moves from, and nowhere else" in {
    val window = harness
    window.control.publishChrome(
      ChromeRegions(800, 600, IArray(SdlRect(0, 0, 800, 30)), IArray(SdlRect(700, 0, 100, 30)), resizeEdge = 6)
    )
    def press(button: Int, down: Boolean, x: Float, y: Float) = SdlEvent.MouseButton(down, button, 1, x, y)
    settled(
      List(
        press(3, down = true, 400.5f, 15.5f),
        press(3, down = false, 400.5f, 15.5f),
        press(1, down = true, 400f, 15f),
        press(3, down = true, 750f, 15f),
        press(3, down = true, 400f, 100f),
        press(3, down = true, 400f, 2f)
      ).traverse_(window.report(_))
    )
    window.commands.asked shouldBe Vector(Asked.SystemMenu(400, 15))
  }

  it should "move itself through the seats it was given, and say it can once one has a pointer" in {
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

  it should "leave a right press to the application while it has published no chrome" in {
    val window = harness
    settled(window.report(SdlEvent.MouseButton(down = true, 3, 1, 400f, 15f)))
    window.commands.asked shouldBe empty
  }

  "An SDL window's full screen" should "be asked of SDL from a windowed window, on Enter or on Toggle" in
    List(FullScreenRequest.Enter, FullScreenRequest.Toggle).foreach { request =>
      val window = harness
      window.control.requestFullScreen(request)
      withClue(s"$request: ")(window.commands.asked shouldBe Vector(Asked.FullScreen(true)))
    }

  it should "ask nothing to leave a full screen the window is not in" in {
    val window = harness
    window.control.requestFullScreen(FullScreenRequest.Leave)
    window.commands.asked shouldBe empty
  }

  it should "be full screen once SDL says the window entered it, and windowed once SDL says it left" in {
    val window = harness
    window.control.requestFullScreen(FullScreenRequest.Enter)
    window.control.isFullScreen shouldBe false
    settled(window.report(SdlEvent.WindowKind.EnterFullScreen, 0, 0))
    window.control.isFullScreen shouldBe true
    settled(window.report(SdlEvent.WindowKind.LeaveFullScreen, 0, 0))
    window.control.isFullScreen shouldBe false
  }

  it should "be left through SDL from full screen, on Leave or on Toggle" in
    List(FullScreenRequest.Leave, FullScreenRequest.Toggle).foreach { request =>
      val window = harness
      settled(window.report(SdlEvent.WindowKind.EnterFullScreen, 0, 0))
      window.control.requestFullScreen(request)
      withClue(s"$request: ")(window.commands.asked shouldBe Vector(Asked.FullScreen(false)))
    }

  // The compositor can take a window out of full screen without asking; a toggle then means "back in".
  it should "resolve a toggle against what SDL last said, so one the compositor left is entered again" in {
    val window = harness
    settled(
      window.report(SdlEvent.WindowKind.EnterFullScreen, 0, 0) *>
        window.report(SdlEvent.WindowKind.LeaveFullScreen, 0, 0)
    )
    window.control.requestFullScreen(FullScreenRequest.Toggle)
    window.commands.asked shouldBe Vector(Asked.FullScreen(true))
  }

  "The surface of an SDL window" should "be laid out in the current cells over the window's logical size" in {
    val window  = harness
    val surface = window.control.surface
    surface.metrics shouldBe cells
    surface.viewportSize shouldBe ViewportSize(80, 30)
    (surface.geometry.logicalWidthPx, surface.geometry.logicalHeightPx) shouldBe (800, 600)
    surface.geometry.deviceScale shouldBe DeviceScale(2.0, 2.0)
  }

  it should "stay as it was read while the window goes on changing" in {
    val window = harness
    val before = window.control.surface
    settled(window.report(SdlEvent.WindowKind.Resized, 1000, 400))
    before.viewportSize shouldBe ViewportSize(80, 30)
    window.control.surface.viewportSize shouldBe ViewportSize(100, 20)
    window.control.surface.geometry.identity shouldBe before.geometry.identity
  }

  it should "follow the window's pixels, not the scale asked for text" in {
    val window = harness
    settled(
      window.report(SdlEvent.WindowKind.PixelSizeChanged, 800, 600) *>
        window.report(SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, 0, 0), scale = 1.5)
    )
    window.control.surface.geometry.deviceScale shouldBe DeviceScale(1.0, 1.0)
  }

  // A frame even one row taller or shorter than the framebuffer is shown shifted: GL counts its rows from the bottom.
  it should "cover exactly the window's pixels at every fractional scale" in {
    val sizes =
      for
        scale  <- List(1.0, 1.25, 1.5, 1.75, 2.0, 2.5)
        width  <- 400 to 420
        height <- 300 to 320
      yield (width, height, Math.round(width * scale).toInt, Math.round(height * scale).toInt)
    val wrong = sizes.filterNot { (width, height, pixelWidth, pixelHeight) =>
      val geometry = SdlWindowControl
        .Extent(width, height, pixelWidth, pixelHeight)
        .geometry(ScreenIdentity(new Object))
      (geometry.deviceWidthPx, geometry.deviceHeightPx) == (pixelWidth, pixelHeight)
    }
    wrong shouldBe empty
  }

  it should "keep a whole scale whole, so rows can be scrolled by copying them" in {
    SdlWindowControl.Extent(801, 601, 1602, 1202).deviceScale shouldBe 2.0
    SdlWindowControl.Extent(801, 601, 1202, 902).deviceScale shouldBe 1.5
  }

  "A window the desktop sizes in pixels" should "be laid out and drawn at the desktop's scale" in {
    val surface = onX11.control.surface
    surface.viewportSize shouldBe ViewportSize(80, 30)
    (surface.geometry.logicalWidthPx, surface.geometry.logicalHeightPx) shouldBe (800, 600)
    surface.geometry.deviceScale shouldBe DeviceScale(2.0, 2.0)
  }

  it should "keep, ask for and be opened again at its size in logical pixels" in {
    val window = onX11
    window.control.currentPreferredWindowSize shouldBe PreferredWindowSize(800, 600)
    window.control.resizeToPreferred(PreferredWindowSize(1000, 700))
    window.commands.asked shouldBe Vector(Asked.Size(2000, 1400))
  }

  it should "place the input method's candidates in the desktop's pixels" in {
    val window = onX11
    window.control.textInputAt(PixelRect(10, 20, 2, 16))
    window.commands.asked shouldBe Vector(Asked.TextInputAt(SdlRect(20, 40, 4, 32)))
  }

  it should "follow the scale when the desktop changes it" in {
    val window  = onX11
    val resized = counting(window.control.setOnResize)
    settled(window.report(SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, 0, 0), scale = 1.0))
    resized() shouldBe 1
    window.control.doResizeIfNecessary() shouldBe Some(ViewportSize(160, 60))
    window.control.surface.geometry.deviceScale shouldBe DeviceScale(1.0, 1.0)
    window.control.windowUnits shouldBe WindowUnits.Logical
    window.commands.asked shouldBe Vector(Asked.MinimumSize(400, 300))
  }

  it should "stay at the desktop's scale at any size, and say which pixels a frame leaves over" in {
    val sizes =
      for
        scale  <- List(1.25, 1.5, 1.75, 2.0, 2.5)
        width  <- 800 to 810
        height <- 600 to 610
      yield (scale, width, height)
    val wrong = sizes.filterNot { (scale, width, height) =>
      val geometry = SdlWindowControl
        .Extent(width, height, width, height, WindowUnits(scale))
        .geometry(ScreenIdentity(new Object))
      geometry.deviceScale == DeviceScale(scale, scale) &&
      geometry.windowPixels.contains(DevicePixels(width, height)) &&
      (0 to scale.ceil.toInt).contains(width - geometry.deviceWidthPx) &&
      (0 to scale.ceil.toInt).contains(height - geometry.deviceHeightPx)
    }
    wrong shouldBe empty
  }
