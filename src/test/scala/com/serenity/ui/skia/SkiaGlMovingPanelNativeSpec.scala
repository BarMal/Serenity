package com.serenity.ui.skia

import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future}
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import com.serenity.testkit.{SdlNativeTest, TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{BackendCaches, CaretPaint, ScreenIdentity, ThumbPaint}
import com.serenity.ui.sdl.{GlProbe, Sdl}
import org.jetbrains.skia.{Color, Image, Rect, Surface}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A panel in motion over the presented frame, on a GL window on the `offscreen` driver (Mesa's software GL), through
  * `sbt sdlNativeTest`.
  */
@DoNotDiscover
class SkiaGlMovingPanelNativeSpec extends AnyFlatSpec with Matchers with SkiaGlWindowFixture:

  private val red   = RenderColor.fromArgb(0xffff0000)
  private val green = RenderColor.fromArgb(0xff00ff00)
  private val blue  = RenderColor.fromArgb(0xff0000ff)

  private val Red   = Vector(255, 0, 0, 255)
  private val Green = Vector(0, 255, 0, 255)
  private val Blue  = Vector(0, 0, 255, 255)
  private val White = Vector(255, 255, 255, 255)

  private val Width  = 96
  private val Height = 64

  private val settings =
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

  private def await[A](future: Future[A]): A = Await.result(future, 30.seconds)

  /** Runs `use` over a presenter showing a red page; `beforeSwap` is asked what each swap is about to show. */
  private def overRedPage[S, A](beforeSwap: GlProbe => S)(use: (SkiaGlPresenter, () => List[S]) => A): A =
    val seen = new ConcurrentLinkedQueue[S]()
    def look(sdl: Sdl): Unit =
      val _ = seen.add(beforeSwap(new GlProbe(sdl)))
    onWindow { window =>
      SkiaGlPresenter.open(window, look).use {
        case Left(error) => IO.raiseError(new AssertionError(s"no presenter: ${error.describe}"))
        case Right(presenter) =>
          IO {
            await(presenter.draw(settings)(_.pixels.fillPixelRect(0, 0, Width, Height, red))) shouldBe Right(())
            use(presenter, () => seen.asScala.toList)
          }
      }
    }

  private def pixels(points: (Int, Int)*)(probe: GlProbe): List[Vector[Int]] =
    points.toList.map((x, y) => probe.pixel(x, Height - 1 - y))

  private def whitePicture(width: Int, height: Int): Image =
    val surface = Surface.Companion.makeRasterN32Premul(width, height)
    val _       = surface.getCanvas.clear(Color.WHITE)
    val image   = surface.makeImageSnapshot()
    surface.close()
    image

  private def at(x: Float, y: Float, width: Float, height: Float): Rect =
    Rect.Companion.makeXYWH(x, y, width, height)

  /** Carets enough to keep the GPU busy long after a present that fills them has been given to it. They are part of the
    * present itself because Mesa's software GL finishes a surface before another is drawn from it.
    */
  private val slowToFill: List[CaretPaint] =
    List.fill(50000)(CaretPaint(PixelRect(0, 0, Width, Height), RenderColor.fromArgb(0x100000ff)))

  "A moving panel" should "be shown over the page where it is, and not be part of the page" taggedAs SdlNativeTest in {
    val (swaps, page) = overRedPage(pixels((25, 15), (19, 15), (40, 15), (25, 9), (25, 30))) { (presenter, swaps) =>
      presenter.showPanel(Some(MovingPanel(whitePicture(20, 20), at(20f, 10f, 20f, 20f), opacity = 1f)))
      await(presenter.drained())
      (swaps(), await(presenter.withTargets(_.map(made => pixelAt(made.offscreen, 25, 15)))))
    }
    swaps shouldBe List(List(White, Red, Red, Red, Red))
    page shouldBe Some(0xffff0000)
  }

  it should "be drawn at the size of its area, whatever its picture's" taggedAs SdlNativeTest in {
    val swaps = overRedPage(pixels((45, 35), (55, 35), (45, 45))) { (presenter, swaps) =>
      presenter.showPanel(Some(MovingPanel(whitePicture(20, 20), at(10f, 10f, 40f, 30f), opacity = 1f)))
      await(presenter.drained())
      swaps()
    }
    swaps shouldBe List(List(White, Red, Red))
  }

  it should "let the page through as it fades" taggedAs SdlNativeTest in {
    val swaps = overRedPage(pixels((25, 15))) { (presenter, swaps) =>
      presenter.showPanel(Some(MovingPanel(whitePicture(20, 20), at(20f, 10f, 20f, 20f), opacity = 0.5f)))
      await(presenter.drained())
      swaps()
    }
    val List(List(Vector(r, g, b, a))) = swaps: @unchecked
    (r, a) shouldBe (255, 255)
    g should (be >= 126 and be <= 129)
    b shouldBe g
  }

  it should "cover the scrollbar thumbs and be covered by the carets" taggedAs SdlNativeTest in {
    val swaps = overRedPage(pixels((62, 15), (62, 35), (62, 50))) { (presenter, swaps) =>
      presenter.showOverlay(
        List(ThumbPaint(PixelRect(60, 0, 6, 60), green)),
        List(CaretPaint(PixelRect(60, 32, 6, 6), blue))
      )
      await(presenter.drained())
      presenter.showPanel(Some(MovingPanel(whitePicture(20, 20), at(50f, 10f, 30f, 30f), opacity = 1f)))
      await(presenter.drained())
      swaps()
    }
    swaps.lastOption shouldBe Some(List(White, Blue, Green))
  }

  it should "be gone from the next present once there is none" taggedAs SdlNativeTest in {
    val swaps = overRedPage(pixels((25, 15))) { (presenter, swaps) =>
      presenter.showPanel(Some(MovingPanel(whitePicture(20, 20), at(20f, 10f, 20f, 20f), opacity = 1f)))
      await(presenter.drained())
      presenter.showPanel(None)
      await(presenter.drained())
      swaps()
    }
    swaps shouldBe List(List(White), List(Red))
  }

  it should "have the GPU finish the presents it asks for, and no others" taggedAs SdlNativeTest in {
    val finished = overRedPage(_.gpuIdle) { (presenter, finished) =>
      presenter.showCarets(slowToFill)
      await(presenter.drained())
      presenter.showPanel(Some(MovingPanel(whitePicture(20, 20), at(20f, 10f, 20f, 20f), opacity = 1f)))
      await(presenter.drained())
      presenter.showCarets(slowToFill)
      await(presenter.drained())
      finished()
    }
    withClue("a caret's present, the panel's, and a caret's while the panel is up: ") {
      finished shouldBe List(false, true, false)
    }
  }
