package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicInteger

import org.jetbrains.skia.{Canvas, Image}

/** A frame's pixels as images of its row bands, top to bottom. The GPU keeps a texture for each image it has drawn, so
  * a band a frame shares with the last one costs it no upload (#2489).
  */
final private[ui] class LayerImage(val bands: Vector[LayerImage.Band]):

  def draw(canvas: Canvas): Unit =
    bands.foreach { band =>
      val _ = canvas.drawImage(band.image, 0f, band.topPx.toFloat)
    }

  def close(): Unit = bands.foreach(_.release())

private[ui] object LayerImage:

  def whole(image: Image): LayerImage = LayerImage(Vector(Band(image, 0)))

  /** Belongs to whoever made it and to every frame that shares it, and closes its image once the last of them lets go.
    */
  final class Band(val image: Image, val topPx: Int):
    private val holders = new AtomicInteger(1)

    def share(): Band =
      val _ = holders.incrementAndGet()
      this

    def release(): Unit = if holders.decrementAndGet() == 0 then image.close()
