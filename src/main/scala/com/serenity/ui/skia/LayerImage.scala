package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.{BlendMode, Canvas, Image, Paint}

/** A frame's pixels as images as wide as the window, drawn in order: one of all of it, and those of the rows changed
  * since over it. The GPU keeps a texture for each image it has drawn, so one a frame shares with the last costs it no
  * upload (#2489).
  */
final private[ui] class LayerImage(val bands: Vector[LayerImage.Band]):

  def draw(canvas: Canvas): Unit =
    bands.foreach { band =>
      val _ = canvas.drawImage(band.image, 0f, band.topPx.toFloat, LayerImage.Replacing)
    }

  def close(): Unit = bands.foreach(_.release())

private[ui] object LayerImage:

  /** Blended, a pixel no frame has painted would show the one it covers. */
  private val Replacing: Paint =
    val paint = Paint()
    paint.setBlendMode(BlendMode.SRC)
    paint

  def whole(image: Image): LayerImage = LayerImage(Vector(Band(image, 0)))

  /** Belongs to whoever made it and to every frame that shares it, and closes its image once the last of them lets go.
    */
  final class Band(val image: Image, val topPx: Int):
    private val holders = new AtomicInteger(1)

    val area: DeviceArea = DeviceArea(0, topPx, image.getWidth, image.getHeight)

    def share(): Band =
      val _ = holders.incrementAndGet()
      this

    def release(): Unit = if holders.decrementAndGet() == 0 then image.close()
