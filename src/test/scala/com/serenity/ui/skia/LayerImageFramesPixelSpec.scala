package com.serenity.ui.skia

import java.awt.Font
import java.util.concurrent.atomic.AtomicReference
import javax.swing.JPanel

import scala.util.Random

import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{FrameImage, FrameSurfaceFactory, FrameSurfaceRequest, LiftedPixels, RenderSurface}
import com.serenity.ui.terminal.{SwingCanvasGeometry, SwingPresentationSite, SwingWindow}
import org.jetbrains.skia.{Bitmap, Image, Picture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The image frames a window's layer publishes must be pixel for pixel what the raster arm shows after the same frames,
  * however its two surfaces take turns (#2489): typing, scrolling and paging (rows moved), a theme change (everything
  * repainted), carets lifted and put back, frames that keep nothing, and size and scale changes, in sequences of odd
  * and even length, with the frame's changed region reported or not.
  */
class LayerImageFramesPixelSpec extends AnyFlatSpec with Matchers:

  private enum Op:
    case Fill(rect: PixelRect, color: RenderColor)
    case Move(band: PixelRect, dyPx: Int)
    case Repaint(color: RenderColor)
    case Lift(rect: PixelRect, over: RenderColor)
    case PutBack

  final private case class Frame(ops: List[Op], persists: Boolean, reported: Boolean, width: Int, scale: Double)

  final private class ImageHost extends LayerHost:
    val images                          = new AtomicReference(List.empty[Image])
    def baseAvailable: Boolean          = images.get.nonEmpty
    def publish(picture: Picture): Unit = picture.close()
    def publishImage(image: Image): Unit =
      val _ = images.updateAndGet(image :: _)
    def showCarets(carets: List[SwingWindow.CaretPaint]): Unit = ()
    def setCursor(cursor: java.awt.Cursor): Unit               = ()
    def dispose(): Unit                                        = ()
    def onRendered(callback: () => Unit): Unit                 = ()
    def renderApi: String                                      = "FAKE"

  private val Height = 60

  /** One window drawn by one factory, applying frames as the renderer would. */
  final private class Arm(factory: FrameSurfaceFactory):
    val canvas         = new JPanel
    val caches         = TestMeasure.renderCaches()
    val shown          = new AtomicReference(Option.empty[FrameImage])
    private val lifted = new AtomicReference(Option.empty[LiftedPixels])

    def contentKey(frame: Frame): Option[com.serenity.ui.renderer.SurfaceContentIdentity] =
      canvas.setSize(frame.width, Height)
      factory.create(request(frame)).persistentContentKey

    def draw(frame: Frame): Unit =
      canvas.setSize(frame.width, Height)
      val surface = factory.create(request(frame))
      frame.ops.foreach(apply(surface, _))
      surface.flush()

    private def apply(surface: RenderSurface, op: Op): Unit = op match
      case Op.Fill(rect, color) => surface.pixels.fillPixelRect(rect.xPx, rect.yPx, rect.widthPx, rect.heightPx, color)
      case Op.Move(band, dyPx)  => surface.pixelCopying.foreach(_.copyPixels(band, dyPx))
      case Op.Repaint(color)    => surface.pixels.fillPixelRect(0, 0, canvas.getWidth, Height, color)
      case Op.Lift(rect, over) =>
        surface.pixelLifting.foreach { lifting =>
          lifted.set(Some(lifting.lift(rect, None)))
          surface.pixels.fillPixelRect(rect.xPx, rect.yPx, rect.widthPx, rect.heightPx, over)
        }
      case Op.PutBack =>
        for
          lifting <- surface.pixelLifting
          pixels  <- lifted.getAndSet(None)
        do lifting.putBack(pixels)

    private def request(frame: Frame): FrameSurfaceRequest =
      FrameSurfaceRequest(
        CellMetrics(8, 16, 12),
        AwtFonts.spec(new Font(Font.MONOSPACED, Font.PLAIN, 12)),
        SwingCanvasGeometry.of(canvas).copy(deviceScale = DeviceScale(frame.scale, frame.scale)),
        SwingPresentationSite(canvas),
        image => shown.set(Some(image)),
        (w, h, opaque) => FrameImage(w, h, opaque),
        caches.surfaceText,
        caches.backendCaches,
        () => Option.when(frame.reported)(frame.ops.flatMap(reach(frame.width))),
        contentPersists = frame.persists
      )

  private def reach(width: Int)(op: Op): List[PixelRect] = op match
    case Op.Fill(rect, _) => List(rect)
    case Op.Move(_, _)    => Nil // moved rows are known only from the surface's own record, the strictest case
    case Op.Repaint(_)    => List(PixelRect(0, 0, width, Height))
    case Op.Lift(rect, _) => List(rect)
    case Op.PutBack       => Nil

  private def layerPixels(image: Image): Array[Int] =
    val bitmap = Bitmap.Companion.makeFromImage(image)
    Array.tabulate(image.getWidth * image.getHeight)(i =>
      bitmap.getColor(i % image.getWidth, i / image.getWidth) & 0xffffff
    )

  private def rasterPixels(image: FrameImage): Array[Int] = image.argb.map(_ & 0xffffff)

  private def color(random: Random): RenderColor =
    RenderColor.fromRgba(random.nextInt(256), random.nextInt(256), random.nextInt(256))

  private def rect(random: Random, width: Int): PixelRect =
    val x = random.nextInt(width - 4)
    val y = random.nextInt(Height - 4)
    PixelRect(x, y, 1 + random.nextInt(width - x), 1 + random.nextInt(Height - y))

  /** A sequence that mostly keeps one size and scale, as a session does, and now and then changes them. */
  private def frames(random: Random, count: Int): List[Frame] =
    val (_, _, built) = (1 to count).foldLeft((100, 1.0, List.empty[Frame])) {
      case ((width, scale, done), _) =>
        val nextWidth = if random.nextInt(12) == 0 then if width == 100 then 120 else 100 else width
        val nextScale = if random.nextInt(12) == 0 then if scale == 1.0 then 2.0 else 1.0 else scale
        val persists  = random.nextInt(10) != 0
        val ops = List.fill(1 + random.nextInt(3))(random.nextInt(10) match
          case 0 | 1 | 2 | 3 => Op.Fill(rect(random, nextWidth), color(random))
          case 4 | 5 =>
            val top = random.nextInt(Height / 2)
            Op.Move(PixelRect(0, top, nextWidth, Height / 2), random.nextInt(21) - 10)
          case 6 => Op.Repaint(color(random))
          case 7 => Op.Lift(PixelRect(random.nextInt(nextWidth - 3), random.nextInt(Height - 16), 2, 16), color(random))
          case _ => Op.PutBack)
        (nextWidth, nextScale, done :+ Frame(ops, persists, random.nextBoolean(), nextWidth, nextScale))
    }
    built

  "A layer's image frames" should "match the raster arm's frames pixel for pixel after every frame of a session" in
    (1 to 40).foreach { seed =>
      val random = new Random(seed)
      val host   = new ImageHost
      val layer  = new Arm(new LayerSurfaceFactory(_ => host, SkiaRasterSurfaceFactory, LayerFrames.Image))
      val raster = new Arm(SkiaRasterSurfaceFactory)
      frames(random, 8 + random.nextInt(17)).zipWithIndex.foreach {
        case (frame, index) =>
          layer.draw(frame)
          raster.draw(frame)
          val published = host.images.get.headOption.getOrElse(fail(s"seed $seed frame $index published nothing"))
          val expected  = raster.shown.get.getOrElse(fail(s"seed $seed frame $index: the raster arm showed nothing"))
          withClue(s"seed $seed, frame $index ($frame): ") {
            (published.getWidth, published.getHeight) shouldBe (expected.widthPx, expected.heightPx)
            layerPixels(published).sameElements(rasterPixels(expected)) shouldBe true
          }
      }
    }

  it should "offer the renderer one content key across frames that keep their pixels, and a new one on a resize" in {
    val host  = new ImageHost
    val layer = new Arm(new LayerSurfaceFactory(_ => host, SkiaRasterSurfaceFactory, LayerFrames.Image))
    val small = Frame(List(Op.Fill(PixelRect(0, 0, 10, 10), RenderColor.White)), true, true, 100, 1.0)
    layer.draw(small)
    val first = layer.contentKey(small)
    first should not be empty
    layer.draw(small)
    layer.draw(small)
    layer.contentKey(small) shouldBe first
    layer.draw(small.copy(width = 120))
    layer.contentKey(small.copy(width = 120)) should not be first
  }
