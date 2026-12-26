package com.serenity

import java.awt.image.BufferedImage
import java.awt.{Font, Rectangle}
import java.util.concurrent.atomic.AtomicReference

import scala.annotation.unused

import com.serenity.state.manager.RenderCaches
import com.serenity.testkit.{ArgbPixels, AwtFonts, TestMeasure}
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{FontSpec, RenderSurface, ScreenIdentity, ThumbPaint}
import com.serenity.ui.skia.{PaintLog, SkiaRenderSurface, SkiaTextCaches, SkiaThumbInk}
import org.jetbrains.skia.{
  Bitmap,
  BlendMode,
  ColorAlphaType,
  ColorSpace,
  ColorType,
  IRect,
  ImageInfo,
  Paint,
  Rect,
  Surface
}

/** The pixels of one pooled frame, as the pixel specs read and stamp them whatever renders into them. */
trait FramePixels:
  def widthPx: Int
  def heightPx: Int

  /** The colour of one device pixel; the alpha byte is whatever the backing store holds. */
  def rgbAt(x: Int, y: Int): Int

  /** Overwrites one device pixel, as a sentinel that survives only if nothing paints it afterwards. */
  def stamp(x: Int, y: Int, rgb: Int): Unit

  /** Every pixel, row by row. */
  def rgbPixels: Array[Int]

  /** Paints every pixel with `rgb`. */
  def fill(rgb: Int): Unit

  /** Copies the `width` x `height` pixels at (`x`, `y`) of `source`, a frame of the same renderer, to the same place.
    */
  def blit(source: FramePixels, x: Int, y: Int, width: Int, height: Int): Unit

  /** The areas the surface painting this frame recorded painting, in device pixels: what a window copies to the screen
    * beside the planner's rects. A renderer that does not record them reports none.
    */
  def recordedPaint: List[Rectangle] = Nil

  /** Every pixel as it is held, alpha included. */
  final def pixels: ArgbPixels = ArgbPixels.adopting(widthPx, heightPx, rgbPixels)

  /** The frame as an image, for the dump a failed comparison writes. */
  final def toImage: BufferedImage = FramePixels.image(widthPx, heightPx, rgbPixels)

object FramePixels:

  def image(widthPx: Int, heightPx: Int, pixels: Array[Int]): BufferedImage =
    val image = new BufferedImage(widthPx, heightPx, BufferedImage.TYPE_INT_RGB)
    image.setRGB(0, 0, widthPx, heightPx, pixels, 0, widthPx)
    image

/** A renderer the persisted-frame specs can run against: a pooled pixel store and a surface painting into it. A Skia
  * surface does not report the rects it keeps pixels off, so `onKeptOff` is never called.
  */
trait FrameBackend:
  def newFrame(widthPx: Int, heightPx: Int): FramePixels

  /** A copy of `frame` with `thumbs` filled over it at `scale`, as a window presents it. */
  def presented(frame: FramePixels, thumbs: List[ThumbPaint], scale: Double): FramePixels

  def surfaceOver(
    frame: FramePixels,
    metrics: CellMetrics,
    font: FontSpec,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: Double,
    persists: Boolean,
    caches: RenderCaches,
    screen: Option[ScreenIdentity] = None,
    onKeptOff: List[PixelRect] => Unit = _ => ()
  ): RenderSurface

  /** The surface over an AWT font, for the specs that still build one (#2660): only one alternative of an overload may
    * have defaults, so the screen comes in a second alternative.
    */
  final def surfaceOver(
    frame: FramePixels,
    metrics: CellMetrics,
    font: Font,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: Double,
    persists: Boolean,
    caches: RenderCaches
  ): RenderSurface =
    surfaceOver(frame, metrics, AwtFonts.spec(font), logicalWidthPx, logicalHeightPx, scale, persists, caches)

  final def surfaceOver(
    frame: FramePixels,
    metrics: CellMetrics,
    font: Font,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: Double,
    persists: Boolean,
    caches: RenderCaches,
    screen: Option[ScreenIdentity]
  ): RenderSurface =
    surfaceOver(frame, metrics, AwtFonts.spec(font), logicalWidthPx, logicalHeightPx, scale, persists, caches, screen)

/** The renderer the pixel specs paint with: a frame and a surface painting into it, read back as an image. */
object ReferenceFrames:

  final case class Painted(frame: FramePixels, surface: RenderSurface):
    def image: BufferedImage = frame.toImage

  /** The frame over an AWT font, for the specs that still build one (#2660). */
  def over(
    widthPx: Int,
    heightPx: Int,
    metrics: CellMetrics,
    font: Font,
    logicalWidthPx: Int,
    logicalHeightPx: Int
  ): Painted =
    over(widthPx, heightPx, metrics, AwtFonts.spec(font), logicalWidthPx, logicalHeightPx)

  def over(
    widthPx: Int,
    heightPx: Int,
    metrics: CellMetrics,
    font: FontSpec,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: Double = 1.0
  ): Painted =
    val frame = SkiaFrames.newFrame(widthPx, heightPx)
    Painted(
      frame,
      SkiaFrames.surfaceOver(
        frame,
        metrics,
        font,
        logicalWidthPx,
        logicalHeightPx,
        scale,
        persists = false,
        TestMeasure.renderCaches()
      )
    )

/** Reading a raster `Surface` back: the CPU pixels, as `0xAARRGGBB` ints, row by row. */
object SkiaPixels:

  def read(surface: Surface): Array[Int] =
    val info =
      ImageInfo(
        surface.getWidth,
        surface.getHeight,
        ColorType.BGRA_8888,
        ColorAlphaType.PREMUL,
        ColorSpace.Companion.getSRGB()
      )
    val whole = Bitmap()
    val bytes =
      try
        require(whole.allocPixels(info) && surface.readPixels(whole, 0, 0), "cannot read the surface")
        whole.readPixels(info, surface.getWidth * 4, 0, 0)
      finally whole.close()
    val pixels = new Array[Int](surface.getWidth * surface.getHeight)
    java.nio.ByteBuffer.wrap(bytes).order(java.nio.ByteOrder.LITTLE_ENDIAN).asIntBuffer().get(pixels)
    pixels

/** Skia painting into an off-screen raster `Surface`: the CPU rasteriser, with no window, so it runs in CI. */
object SkiaFrames extends FrameBackend:

  final private class SkiaFrame(val surface: Surface) extends FramePixels:
    val log: AtomicReference[Option[PaintLog]] = AtomicReference(None)

    def widthPx: Int  = surface.getWidth
    def heightPx: Int = surface.getHeight

    override def recordedPaint: List[Rectangle] = log.get.fold(List.empty[Rectangle])(_.rects)

    def rgbAt(x: Int, y: Int): Int =
      val pixel = Bitmap()
      require(
        pixel.allocPixels(ImageInfo.Companion.makeN32Premul(1, 1)) && surface.readPixels(pixel, x, y),
        s"cannot read pixel $x,$y"
      )
      pixel.getColor(0, 0)

    def stamp(x: Int, y: Int, rgb: Int): Unit =
      val ink = Paint()
      ink.setBlendMode(BlendMode.SRC)
      ink.setColor(0xff000000 | rgb)
      val _ = surface.getCanvas.drawRect(Rect.Companion.makeXYWH(x.toFloat, y.toFloat, 1f, 1f), ink)

    def rgbPixels: Array[Int] = SkiaPixels.read(surface)

    def fill(rgb: Int): Unit = surface.getCanvas.clear(0xff000000 | rgb)

    def blit(source: FramePixels, x: Int, y: Int, width: Int, height: Int): Unit = source match
      case from: SkiaFrame =>
        val copy = Paint()
        copy.setBlendMode(BlendMode.SRC)
        val image = from.surface.makeImageSnapshot(IRect.Companion.makeXYWH(x, y, width, height))
        try surface.getCanvas.drawImage(image, x.toFloat, y.toFloat, copy)
        finally image.close()
      case other => throw new IllegalArgumentException(s"not a Skia frame: $other")

  def newFrame(widthPx: Int, heightPx: Int): FramePixels =
    new SkiaFrame(Surface.Companion.makeRasterN32Premul(widthPx, heightPx))

  def presented(frame: FramePixels, thumbs: List[ThumbPaint], scale: Double): FramePixels =
    val copy = newFrame(frame.widthPx, frame.heightPx)
    copy.blit(frame, 0, 0, frame.widthPx, frame.heightPx)
    copy match
      case skia: SkiaFrame => SkiaThumbInk.draw(skia.surface.getCanvas, thumbs, scale, scale)
      case other           => throw new IllegalArgumentException(s"not a Skia frame: $other")
    copy

  def surfaceOver(
    frame: FramePixels,
    metrics: CellMetrics,
    font: FontSpec,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: Double,
    persists: Boolean,
    caches: RenderCaches,
    screen: Option[ScreenIdentity],
    @unused onKeptOff: List[PixelRect] => Unit
  ): RenderSurface =
    frame match
      case skia: SkiaFrame =>
        if persists then
          val (surface, log) = PaintLog.retaining(
            skia.surface,
            metrics,
            font,
            logicalWidthPx,
            logicalHeightPx,
            scale,
            SkiaTextCaches.of(caches.backendCaches),
            caches.styledFonts,
            screen.getOrElse(ScreenIdentity(skia))
          )
          skia.log.set(Some(log))
          surface
        else
          SkiaRenderSurface.onCanvas(
            skia.surface.getCanvas,
            metrics,
            font,
            logicalWidthPx,
            logicalHeightPx,
            scale,
            SkiaTextCaches.of(caches.backendCaches),
            caches.styledFonts
          )
      case other => throw new IllegalArgumentException(s"not a Skia frame: $other")
