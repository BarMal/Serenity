package com.serenity.ui.skia

import java.awt.image.BufferedImage
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.CaretPaint
import org.jetbrains.skia.Surface

/** The carets of a window that presents its frames as images. Skia draws each caret with [[SkiaCaretInk]], as the GPU
  * layer does, into a transparent tile the window lays over the frame. A blink, or a caret that moved, looks the same
  * as a caret already drawn, so the drawing is kept and shown again.
  */
final class SkiaCaretTiles:
  import SkiaCaretTiles.*

  private val tiles = new AtomicReference(Map.empty[Look, BufferedImage])
  private val draws = new AtomicInteger(0)

  /** `caret`, in logical pixels, drawn for a frame of `scaleX` x `scaleY` device pixels to each. */
  def tileFor(caret: CaretPaint, scaleX: Double, scaleY: Double): Tile =
    val leftPx = math.floor(caret.rect.xPx * scaleX).toInt
    val topPx  = math.floor(caret.rect.yPx * scaleY).toInt
    val look = Look(atOrigin(caret), scaleX, scaleY, caret.rect.xPx * scaleX - leftPx, caret.rect.yPx * scaleY - topPx)
    Tile(leftPx, topPx, tiles.get().getOrElse(look, remember(look)))

  private def remember(look: Look): BufferedImage =
    val drawn = draw(look)
    val _     = draws.incrementAndGet()
    val _     = tiles.updateAndGet(kept => (if kept.size >= Kept then Map.empty else kept).updated(look, drawn))
    drawn

  /** How many carets were drawn rather than shown again. */
  private[serenity] def drawn: Int = draws.get()

  private[serenity] def kept: Int = tiles.get().size

object SkiaCaretTiles:

  /** As many caret looks as a window plausibly shows at once (carets of several styles and colours); past that the
    * drawings are dropped, not grown without bound.
    */
  val Kept: Int = 16

  def apply(): SkiaCaretTiles = new SkiaCaretTiles

  /** A drawn caret and where its top-left device pixel goes on the frame. */
  final case class Tile(leftPx: Int, topPx: Int, image: BufferedImage)

  /** What decides a caret's pixels: its shape at the origin, the scale, and where it falls within a device pixel. */
  final private case class Look(caret: CaretPaint, scaleX: Double, scaleY: Double, offsetX: Double, offsetY: Double)

  private def atOrigin(caret: CaretPaint): CaretPaint =
    caret.copy(
      rect = PixelRect(0, 0, caret.rect.widthPx, caret.rect.heightPx),
      body = caret.body.map(body =>
        PixelRect(body.xPx - caret.rect.xPx, body.yPx - caret.rect.yPx, body.widthPx, body.heightPx)
      )
    )

  private def draw(look: Look): BufferedImage =
    val widthPx  = math.ceil(look.offsetX + look.caret.rect.widthPx * look.scaleX).toInt.max(1)
    val heightPx = math.ceil(look.offsetY + look.caret.rect.heightPx * look.scaleY).toInt.max(1)
    val surface  = Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx, heightPx))
    try
      val canvas = surface.getCanvas
      val _      = canvas.clear(0).translate(look.offsetX.toFloat, look.offsetY.toFloat)
      val _      = canvas.scale(look.scaleX.toFloat, look.scaleY.toFloat)
      SkiaCaretInk.draw(canvas, List(look.caret), 1f)
      val image = new BufferedImage(widthPx, heightPx, BufferedImage.TYPE_INT_ARGB_PRE)
      RasterFrames.copyWhole(surface, image)
      opaqueIfFilled(image)
    finally surface.close()

  /** A tile Skia filled edge to edge (a plain caret in an opaque colour) is copied over the frame rather than blended,
    * which is what a blink of the commonest caret costs.
    */
  private def opaqueIfFilled(image: BufferedImage): BufferedImage =
    val (width, height) = (image.getWidth, image.getHeight)
    val pixels          = image.getRGB(0, 0, width, height, new Array[Int](width * height), 0, width)
    if pixels.forall(_ >>> 24 == 0xff) then
      val opaque = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
      opaque.setRGB(0, 0, width, height, pixels, 0, width)
      opaque
    else image
