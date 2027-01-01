package com.serenity.ui.skia

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.state.models.CaretStyle
import com.serenity.testkit.{SdlNativeTest, TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{BackendCaches, CaretPaint, RenderSurface, ScreenIdentity, ThumbPaint}
import com.serenity.ui.sdl.{Sdl, SdlGlWindow, SdlWindow, WindowBuffers}
import org.jetbrains.skia.{Image, Rect, Surface}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A present that copies only what the window's buffer lacks shows, at every swap, what copying the whole frame would
  * (#2489). On SDL's `offscreen` driver through `sbt sdlNativeTest`.
  */
@DoNotDiscover
class SkiaGlPartialPresentNativeSpec extends AnyFlatSpec with Matchers with ShownFrames:

  private val Width  = 240
  private val Height = 160
  private val Whole  = Width * Height

  private val red   = RenderColor.fromArgb(0xffff0000)
  private val green = RenderColor.fromArgb(0xff00ff00)
  private val blue  = RenderColor.fromArgb(0xff0000ff)
  private val grey  = RenderColor.fromArgb(0xff808080)
  private val veil  = RenderColor.fromArgb(0x80ffff00)

  private def newSettings(): GlFrameSettings =
    GlFrameSettings(
      CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10),
      TestFontSpecs.logical("Monospaced", 12),
      Width,
      Height,
      1.0,
      TestMeasure.renderCaches().surfaceText,
      new BackendCaches,
      ScreenIdentity(new Object)
    )

  private def fill(x: Int, y: Int, width: Int, height: Int, color: RenderColor)(surface: RenderSurface): Unit =
    surface.pixels.fillPixelRect(x, y, width, height, color)

  private def background(color: RenderColor): RenderSurface => Unit = fill(0, 0, Width, Height, color)

  private def text(row: Int, words: String)(surface: RenderSurface): Unit =
    surface.setBackgroundColor(grey)
    surface.setForegroundColor(blue)
    surface.putString(1, row, words)

  private def moveUp(byPx: Int)(surface: RenderSurface): Unit =
    surface.pixelCopying
      .getOrElse(fail("a retained GL frame offers no pixel copy"))
      .copyPixels(PixelRect(0, 40, Width, 80), -byPx)
    surface.pixels.fillPixelRect(0, 120 - byPx, Width, byPx, green)

  private val plain = CaretPaint(PixelRect(40, 30, 2, 13), blue)
  private val styled =
    CaretPaint.styled(PixelRect(70, 50, 2, 13), red, CaretStyle(italic = true, underline = true, shadow = true))

  private def shows(script: (Window, GlFrameSettings) => Unit): Unit =
    List(1, 2, 3).foreach { count =>
      val full    = run(count, tellsAge = false, Width, Height)(script(_, newSettings()))
      val partial = run(count, tellsAge = true, Width, Height)(script(_, newSettings()))
      withClue(s"$count buffers: ") {
        partial.shown should have size full.shown.size.toLong
        partial.shown.size should be > 3
        differences(full.shown, partial.shown, Width, Height) shouldBe empty
      }
    }

  private def frame(window: Window, settings: GlFrameSettings)(render: RenderSurface => Unit): Unit =
    window.draw(settings)(render) shouldBe Right(())
    window.present()

  private def writeAndScroll(window: Window, settings: GlFrameSettings): Unit =
    frame(window, settings)(background(grey))
    (0 until 4).foreach(step => frame(window, settings)(fill(step * 30, step * 20, 20, 15, red)))
    (3 until 8).foreach(row => frame(window, settings)(text(row, s"line number $row")))
    (1 to 4).foreach(_ => frame(window, settings)(moveUp(13)))
    (0 until 3).foreach(_ => window.present())

  "A partial present" should "show every fill, line of text and moved row" taggedAs SdlNativeTest in
    shows(writeAndScroll)

  it should "do so from the ages a Wayland compositor's own buffers tell" taggedAs SdlNativeTest in {
    assume(sys.env.contains("WAYLAND_DISPLAY"), "no Wayland compositor to be given buffers by")
    val told = new AtomicInteger(0)
    val watched = (sdl: Sdl, window: SdlWindow) =>
      new WindowBuffers:
        private val buffers = WindowBuffers.of(sdl, window)
        def age: Option[Int] =
          val known = buffers.age
          known.foreach(_ => told.incrementAndGet())
          known
        export buffers.swap
    val tiled = new AtomicReference((Width, Height))
    def shown(buffers: (Sdl, SdlWindow) => WindowBuffers) =
      shownOn("wayland", buffers, () => (), Width, Height, tiledSize) { window =>
        tiled.set(window.pixels)
        val (width, height) = window.pixels
        writeAndScroll(window, newSettings().copy(logicalWidthPx = width, logicalHeightPx = height))
      }
    val full            = shown(WindowBuffers.unknown)
    val partial         = shown(watched)
    val (width, height) = tiled.get

    told.get should be > 0
    partial should have size full.size.toLong
    withClue(s"on a $width by $height window: ")(differences(full, partial, width, height) shouldBe empty)
  }

  /** The size the compositor gave the window: a tiling one resizes it once it is shown, and a frame smaller than its
    * window is always copied whole, which would leave nothing for the buffers' ages to save.
    */
  private def tiledSize(window: SdlGlWindow): IO[(Int, Int)] =
    def resized(left: Int): IO[Option[(Int, Int)]] =
      window.takeResize.flatMap {
        case None if left > 0 => IO.sleep(20.millis) *> resized(left - 1)
        case other            => IO.pure(other)
      }
    resized(100).map(_.getOrElse(window.pixelSizeNow))

  it should "take carets and thumbs off where they were, and put them where they are" taggedAs SdlNativeTest in
    shows { (window, settings) =>
      frame(window, settings)(background(grey))
      val overlays = List(
        (Nil, List(plain)),
        (Nil, Nil),
        (List(ThumbPaint(PixelRect(230, 10, 6, 40), veil)), List(plain, styled)),
        (List(ThumbPaint(PixelRect(230, 30, 6, 40), veil)), List(styled)),
        (List(ThumbPaint(PixelRect(230, 60, 6, 40), veil)), Nil),
        (Nil, List(plain.copy(rect = PixelRect(47, 30, 2, 13)))),
        (Nil, Nil)
      )
      (overlays ++ overlays).foreach { (thumbs, carets) =>
        window.presenter.showOverlay(thumbs, carets)
        window.settle()
      }
    }

  it should "take a moving panel off where it was, and put it where it is" taggedAs SdlNativeTest in {
    val picture: Image =
      val painted = Surface.Companion.makeRasterN32Premul(40, 30)
      painted.getCanvas.clear(0xff00ff00.toInt)
      val snapshot = painted.makeImageSnapshot()
      painted.close()
      snapshot
    try
      shows { (window, settings) =>
        frame(window, settings)(background(grey))
        List(Some(10f), Some(30f), Some(80f), None, Some(20f), None).foreach { left =>
          window.presenter.showPanel(left.map(x => MovingPanel(picture, Rect.Companion.makeXYWH(x, 20f, 40f, 30f), 1f)))
          window.settle()
        }
      }
    finally picture.close()
  }

  it should "show frames that were drawn between two presents, and a present that drew none" taggedAs SdlNativeTest in
    shows { (window, settings) =>
      frame(window, settings)(background(grey))
      (0 until 5).foreach { step =>
        window.draw(settings)(fill(step * 20, 0, 15, 15, red)) shouldBe Right(())
        window.draw(settings)(fill(step * 20, 100, 15, 15, blue)) shouldBe Right(())
        window.present()
        window.present()
      }
    }

  it should "show what a frame that failed left behind" taggedAs SdlNativeTest in
    shows { (window, settings) =>
      (0 until 4).foreach(step => frame(window, settings)(fill(step * 60, 0, 60, Height, grey)))
      window
        .draw(settings) { surface =>
          fill(100, 100, 30, 30, red)(surface)
          surface.flush()
          throw new IllegalStateException("boom")
        }
        .isLeft shouldBe true
      (0 until 4).foreach(_ => window.present())
    }

  it should "show the whole frame on a buffer the compositor handed out anew" taggedAs SdlNativeTest in
    shows { (window, settings) =>
      frame(window, settings)(background(grey))
      (0 until 4).foreach(step => frame(window, settings)(fill(step * 30, 0, 20, 15, red)))
      window.recycleBuffers()
      (0 until 4).foreach(step => frame(window, settings)(fill(step * 30, 60, 20, 15, blue)))
    }

  it should "show the whole frame at a new scale, a new size and in new colours" taggedAs SdlNativeTest in
    shows { (window, settings) =>
      frame(window, settings)(background(grey))
      (0 until 3).foreach(step => frame(window, settings)(fill(step * 30, 0, 20, 15, red)))
      val doubled = settings.copy(logicalWidthPx = Width / 2, logicalHeightPx = Height / 2, deviceScale = 2.0)
      frame(window, doubled)(background(blue))
      (0 until 3).foreach(step => frame(window, doubled)(fill(step * 15, 0, 10, 7, red)))
      window.presenter.showCarets(List(plain))
      window.settle()
      val smaller = settings.copy(logicalWidthPx = Width - 20, logicalHeightPx = Height - 20)
      frame(window, smaller)(background(green))
      (0 until 3).foreach(step => frame(window, smaller)(fill(step * 30, 0, 20, 15, red)))
      frame(window, settings)(background(green))
      (0 until 4).foreach(step => frame(window, settings)(fill(step * 30, 60, 20, 15, blue)))
    }

  "A caret's blink" should "tell the compositor of the caret alone" taggedAs SdlNativeTest in {
    val settings = newSettings()
    val blinks = run(count = 2, tellsAge = true, Width, Height) { window =>
      frame(window, settings)(background(grey))
      window.presenter.showCarets(List(plain))
      window.settle()
      window.presenter.showCarets(Nil)
      window.settle()
    }
    blinks.changes.map(areaOf(_, Whole)) shouldBe Vector(Whole, 4 * 15, 4 * 15)
  }
