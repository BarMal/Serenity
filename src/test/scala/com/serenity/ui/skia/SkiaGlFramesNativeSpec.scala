package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.testkit.{AwtFonts, SdlNativeTest, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect, RoundedCorners}
import com.serenity.ui.renderer.{
  BackendCaches,
  CornerUnderlay,
  LiftedPixels,
  RenderSurface,
  ScreenIdentity,
  SurfaceContentIdentity
}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The renderer's own drawing, run over the persistent offscreen surface of a GL window. On the `offscreen` driver
  * (Mesa's software GL), through `sbt sdlNativeTest`.
  */
@DoNotDiscover
class SkiaGlFramesNativeSpec extends AnyFlatSpec with Matchers with SkiaGlWindowFixture:

  private val red  = RenderColor.fromArgb(0xffff0000)
  private val blue = RenderColor.fromArgb(0xff0000ff)

  private val metrics = CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10)
  private val font    = AwtFonts.spec(new java.awt.Font(java.awt.Font.MONOSPACED, java.awt.Font.PLAIN, 12))

  private def settings(width: Int, height: Int, backend: BackendCaches, screen: ScreenIdentity) =
    GlFrameSettings(metrics, font, width, height, 1.0, TestMeasure.renderCaches().surfaceText, backend, screen)

  private def withFrames[A](use: (SkiaGlFrames, SkiaGlTargets, GlFrameSettings) => A): A =
    onWindow(_.onSdlThread { owner =>
      SkiaGlContext.open(owner) match
        case Right(context) =>
          val targets = SkiaGlTargets(context)
          try
            use(
              SkiaGlFrames(context, targets),
              targets,
              settings(96, 64, new BackendCaches, ScreenIdentity(new Object))
            )
          finally
            targets.close()
            context.close()
        case Left(error) => throw new AssertionError(s"no Skia GL context: ${error.describe}")
    })

  private def pixel(targets: SkiaGlTargets, settings: GlFrameSettings, x: Int, y: Int): Int =
    val made = targets
      .ensure(settings.logicalWidthPx, settings.logicalHeightPx, settings.deviceScale)
      .fold(reason => throw new AssertionError(reason), identity)
    pixelAt(made.offscreen, x, y)

  private def fill(x: Int, y: Int, color: RenderColor)(surface: RenderSurface): Unit =
    surface.pixels.fillPixelRect(x, y, 20, 20, color)

  private def band(y: Int, color: RenderColor)(surface: RenderSurface): Unit =
    surface.pixels.fillPixelRect(0, y, 96, 20, color)

  private def scroll(from: PixelRect, dyPx: Int)(surface: RenderSurface): Unit =
    surface.pixelCopying.getOrElse(fail("a retained GL frame offers no pixel copy")).copyPixels(from, dyPx)

  private def columnAt(targets: SkiaGlTargets, settings: GlFrameSettings, ys: Int*): List[Int] =
    ys.toList.map(pixel(targets, settings, 5, _))

  "A direct-drawn frame" should "land on the persistent offscreen surface" taggedAs SdlNativeTest in {
    val drawn = withFrames { (frames, targets, frame) =>
      frames.draw(frame)(fill(0, 0, red)) shouldBe Right(())
      pixel(targets, frame, 5, 5)
    }
    drawn shouldBe 0xffff0000.toInt
  }

  it should "leave the pixels of the frame before it where it does not draw" taggedAs SdlNativeTest in {
    val (first, second) = withFrames { (frames, targets, frame) =>
      frames.draw(frame)(fill(0, 0, red)) shouldBe Right(())
      frames.draw(frame)(fill(40, 0, blue)) shouldBe Right(())
      (pixel(targets, frame, 5, 5), pixel(targets, frame, 45, 5))
    }
    first shouldBe 0xffff0000.toInt
    second shouldBe 0xff0000ff
  }

  it should "show the renderer the same content key until the size changes" taggedAs SdlNativeTest in {
    // The renderer compares the key it kept (a closed surface after a resize) with the live one, as this does.
    val (present, same, changed) = withFrames { (frames, _, frame) =>
      def keyOf(settings: GlFrameSettings): Option[SurfaceContentIdentity] =
        val seen = new AtomicReference(Option.empty[SurfaceContentIdentity])
        frames.draw(settings)(surface => seen.set(surface.persistentContentKey)) shouldBe Right(())
        seen.get()
      val first   = keyOf(frame)
      val again   = keyOf(frame)
      val resized = keyOf(frame.copy(logicalWidthPx = 120, logicalHeightPx = 80))
      (first.nonEmpty && resized.nonEmpty, again == first, resized != first)
    }
    present shouldBe true
    same shouldBe true
    changed shouldBe true
  }

  it should "report a renderer that throws, and draw the next frame" taggedAs SdlNativeTest in {
    val (failure, drawn) = withFrames { (frames, targets, frame) =>
      val failure = frames.draw(frame)(_ => throw new IllegalStateException("boom"))
      frames.draw(frame)(fill(0, 0, red)) shouldBe Right(())
      (failure, pixel(targets, frame, 5, 5))
    }
    failure.left.map(_.contains("boom")) shouldBe Left(true)
    drawn shouldBe 0xffff0000.toInt
  }

  "A scroll on the GL surface" should "move the rows up, as the CPU surface does" taggedAs SdlNativeTest in {
    val column = withFrames { (frames, targets, frame) =>
      frames.draw(frame)(band(20, red)) shouldBe Right(())
      frames.draw(frame)(scroll(PixelRect(0, 20, 96, 20), -20)) shouldBe Right(())
      columnAt(targets, frame, 5)
    }
    column shouldBe List(0xffff0000.toInt)
  }

  it should "read every source row as it was before the move, when moving down over itself" taggedAs SdlNativeTest in {
    val column = withFrames { (frames, targets, frame) =>
      frames.draw(frame)(surface =>
        band(0, red)(surface); band(20, blue)(surface)
      ) shouldBe Right(())
      frames.draw(frame)(scroll(PixelRect(0, 0, 96, 40), 10)) shouldBe Right(())
      columnAt(targets, frame, 15, 25, 35, 45)
    }
    column shouldBe List(0xffff0000.toInt, 0xffff0000.toInt, 0xff0000ff, 0xff0000ff)
  }

  private def lifting(surface: RenderSurface) =
    surface.pixelLifting.getOrElse(fail("a retained GL frame offers no pixel lifting"))

  "Pixels lifted off the GL surface" should "be put back as they were after something is drawn over them" taggedAs SdlNativeTest in {
    val column = withFrames { (frames, targets, frame) =>
      val held = new AtomicReference(Option.empty[LiftedPixels])
      frames.draw(frame)(surface =>
        band(0, red)(surface); band(20, blue)(surface)
      ) shouldBe Right(())
      frames.draw(frame) { surface =>
        held.set(Some(lifting(surface).lift(PixelRect(0, 10, 96, 20), None)))
        surface.pixels.fillPixelRect(0, 10, 96, 20, RenderColor.fromArgb(0xff00ff00))
      } shouldBe Right(())
      frames.draw(frame)(surface => held.get().foreach(lifting(surface).putBack)) shouldBe Right(())
      columnAt(targets, frame, 5, 15, 25, 35)
    }
    column shouldBe List(0xffff0000.toInt, 0xffff0000.toInt, 0xff0000ff, 0xff0000ff)
  }

  it should "be lifted again into spare storage, and put back from there" taggedAs SdlNativeTest in {
    val column = withFrames { (frames, targets, frame) =>
      val held = new AtomicReference(Option.empty[LiftedPixels])
      frames.draw(frame)(band(0, red)) shouldBe Right(())
      frames.draw(frame)(surface => held.set(Some(lifting(surface).lift(PixelRect(0, 0, 96, 20), None)))) shouldBe
        Right(())
      frames.draw(frame) { surface =>
        held.get().foreach(lifting(surface).putBack)
        band(0, blue)(surface)
        held.set(Some(lifting(surface).lift(PixelRect(0, 0, 96, 20), held.get())))
        surface.pixels.fillPixelRect(0, 0, 96, 20, RenderColor.fromArgb(0xff00ff00))
      } shouldBe Right(())
      frames.draw(frame)(surface => held.get().foreach(lifting(surface).putBack)) shouldBe Right(())
      columnAt(targets, frame, 5)
    }
    column shouldBe List(0xff0000ff)
  }

  it should "stay on the GPU, never read back into CPU memory" taggedAs SdlNativeTest in {
    val lifted = withFrames { (frames, _, frame) =>
      val held = new AtomicReference(Option.empty[LiftedPixels])
      frames.draw(frame)(surface => held.set(Some(lifting(surface).lift(PixelRect(0, 0, 20, 20), None)))) shouldBe
        Right(())
      held.get()
    }
    lifted.collect { case _: SkiaLiftedPixels => "read back into a CPU bitmap" } shouldBe None
  }

  private val chromeRow   = RenderColor.fromArgb(0xff111821)
  private val clearColour = RenderColor.fromArgb(0xff0b0f14)
  private val header      = RenderColor.fromArgb(0xff24556d)

  /** A pane header as the window draws one at 2x: 11x15 cells, the second row, top corners rounded (radius 12, capped
    * to half the row), over a first row of another colour that later frames keep rather than redraw. Answers the pixels
    * of that first row after the header has been redrawn `times` times.
    */
  private def keptRowAfterHeaders(times: Int): Vector[Int] =
    withFrames { (frames, targets, frame) =>
      val atTwo = frame.copy(metrics = CellMetrics(charWidth = 11, lineHeight = 15, ascent = 12), deviceScale = 2.0)
      frames.draw(atTwo) { surface =>
        surface.pixels.fillPixelRect(0, 0, 96, 64, clearColour)
        surface.pixels.fillPixelRect(0, 0, 96, 15, chromeRow)
      } shouldBe Right(())
      (1 to times).foreach { _ =>
        frames.draw(atTwo)(surface =>
          surface.panelOutlines
            .getOrElse(fail("a GL frame offers no panel outlines"))
            .fillRoundRect(
              0,
              1,
              8,
              1,
              RoundedCorners.Top,
              12,
              header,
              CornerUnderlay(Some(clearColour), Some(clearColour), None, None)
            )
        ) shouldBe Right(())
      }
      val made = targets.ensure(192, 128, 2.0).fold(reason => fail(reason), identity)
      allPixels(made.offscreen).take(192 * 30)
    }

  "A rounded pane header on the GL surface" should "leave the kept row above it as it was, however often it is redrawn" taggedAs SdlNativeTest in {
    keptRowAfterHeaders(20).distinct shouldBe Vector(chromeRow.argb)
  }
