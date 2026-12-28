package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.state.models.PointerShape
import com.serenity.ui.renderer.{CaretPaint, FrameSurfaceFactory, ThumbPaint}
import org.jetbrains.skia.{Bitmap, Picture}

/** A window's image frames without a GL layer, for a spec to see what the layer would show and what it would have to
  * upload for each frame.
  */
final private[serenity] class WatchedImageLayer:

  private val latest = new AtomicReference(Option.empty[LayerImage])
  private val fresh  = new AtomicReference(Vector.empty[Int])

  private object host extends LayerHost:
    def baseAvailable: Boolean          = latest.get.isDefined
    def publish(picture: Picture): Unit = picture.close()

    def publishImage(image: LayerImage): Unit =
      val before = latest.getAndSet(Some(image))
      val added  = image.bands.filterNot(band => before.exists(_.bands.contains(band)))
      val _      = fresh.updateAndGet(_ :+ added.map(_.image.getHeight).sum)
      before.foreach(_.close())

    def showOverlay(thumbs: List[ThumbPaint], carets: List[CaretPaint]): Unit = ()
    def setCursor(shape: PointerShape): Unit                                  = ()
    def dispose(): Unit                                                       = ()
    def onRendered(callback: () => Unit): Unit                                = ()
    def renderApi: String                                                     = "FAKE"

  val factory: FrameSurfaceFactory = new LayerSurfaceFactory(_ => host, SkiaRasterSurfaceFactory, LayerFrames.Image)

  /** The rows of the images each frame brought that the frame before it did not have. */
  def uploadedRows: Vector[Int] = fresh.get

  /** What the layer shows, as `0xRRGGBB`. */
  def pixels: Option[Array[Int]] = latest.get.map { frame =>
    val image  = LayerImages.joined(frame)
    val bitmap = Bitmap.Companion.makeFromImage(image)
    Array.tabulate(image.getWidth * image.getHeight)(i =>
      bitmap.getColor(i % image.getWidth, i / image.getWidth) & 0xffffff
    )
  }
