package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.renderer.{FrameImage, SurfaceSizing}
import com.serenity.ui.terminal.{SwingCanvasGeometry, SwingWindow}

/** Frames for the present benchmarks, shaped like the renderer's: device-size and opaque, taken from the window's own
  * two-image pool, and changed before every present.
  *
  * The change is what matters. Java2D keeps an image that is drawn unchanged as a cached X pixmap, so presenting the
  * same untouched frame again skips the upload every real frame pays and leaves only a server-side copy to time.
  */
final private[perf] class PresentedFrames(
    acquire: (Int, Int, Boolean) => FrameImage,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: DeviceScale
):
  private val widthPx   = SurfaceSizing.deviceImageDimension(logicalWidthPx, scale.x)
  private val heightPx  = SurfaceSizing.deviceImageDimension(logicalHeightPx, scale.y)
  private val presented = new AtomicInteger(0)

  def next(): FrameImage =
    val frame = acquire(widthPx, heightPx, true)
    frame.argb(0) = presented.incrementAndGet()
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
