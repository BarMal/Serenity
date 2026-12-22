package com.serenity.perf

import java.awt.image.{BufferedImage, DataBufferInt}
import java.util.concurrent.atomic.AtomicInteger

import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.renderer.SurfaceSizing
import com.serenity.ui.terminal.{SwingCanvasGeometry, SwingWindow}

/** Frames for the present benchmarks, shaped like the renderer's: device-size and opaque, taken from the window's own
  * two-image pool, and changed before every present, through the image's raw array as `RasterFrames` changes them.
  *
  * Both matter. Java2D keeps an image that is drawn unchanged as a cached X pixmap, so presenting the same untouched
  * frame again skips the upload every real frame pays and leaves only a server-side copy to time. It stops doing so for
  * good once the raw array has been taken, so a frame changed any other way lets a caret blink over it (which draws it
  * unchanged) hit a cache the app's frames never have.
  */
final private[perf] class PresentedFrames(
    acquire: (Int, Int, Int) => BufferedImage,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: DeviceScale
):
  private val widthPx   = SurfaceSizing.deviceImageDimension(logicalWidthPx, scale.x)
  private val heightPx  = SurfaceSizing.deviceImageDimension(logicalHeightPx, scale.y)
  private val presented = new AtomicInteger(0)

  def next(): BufferedImage =
    val frame = acquire(widthPx, heightPx, BufferedImage.TYPE_INT_RGB)
    frame.getRaster.getDataBuffer match
      case pixels: DataBufferInt => pixels.getData()(0) = presented.incrementAndGet()
      case other                 => sys.error(s"${other.getClass.getName} is not the raster the window's frames have")
    frame

private[perf] object PresentedFrames:

  def forWindow(window: SwingWindow): PresentedFrames =
    val canvas = window.canvas
    PresentedFrames(
      window.acquireBaseImage,
      canvas.getWidth.max(1),
      canvas.getHeight.max(1),
      SwingCanvasGeometry.deviceScaleOf(canvas)
    )
