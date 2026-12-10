package com.serenity.ui.skia

import java.awt.Rectangle
import java.awt.image.BufferedImage
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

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
    val leftPx = math.floor(caret.rect.x * scaleX).toInt
    val topPx  = math.floor(caret.rect.y * scaleY).toInt
    val look   = Look(atOrigin(caret), scaleX, scaleY, caret.rect.x * scaleX - leftPx, caret.rect.y * scaleY - topPx)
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
      rect = new Rectangle(0, 0, caret.rect.width, caret.rect.height),
      body =
        caret.body.map(body => new Rectangle(body.x - caret.rect.x, body.y - caret.rect.y, body.width, body.height))
    )

  private def draw(look: Look): BufferedImage =
    val widthPx  = math.ceil(look.offsetX + look.caret.rect.width * look.scaleX).toInt.max(1)
    val heightPx = math.ceil(look.offsetY + look.caret.rect.height * look.scaleY).toInt.max(1)
    val surface  = Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx, heightPx))
    try
      val canvas = surface.getCanvas
      val _      = canvas.clear(0).translate(look.offsetX.toFloat, look.offsetY.toFloat)
      val _      = canvas.scale(look.scaleX.toFloat, look.scaleY.toFloat)
      SkiaCaretInk.draw(canvas, List(look.caret), 1f)
      val image = new BufferedImage(widthPx, heightPx, BufferedImage.TYPE_INT_ARGB_PRE)
      RasterFrames.copyWhole(surface, image)
      image
    finally surface.close()
