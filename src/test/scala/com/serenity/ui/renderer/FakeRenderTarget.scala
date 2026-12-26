package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, FrameGeometry, PixelRect, ViewportSize}
import com.serenity.ui.skia.SkiaCaretCanvases

/** A [[RenderTarget]] with no window system behind it: it hands out images, records what the renderer publishes, and
  * answers the caret overlay the way a window does once a base frame has been published.
  */
final class FakeRenderTarget(
    val metrics: CellMetrics,
    val viewportSize: ViewportSize,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: DeviceScale,
    keepsItsImage: Boolean = false
) extends RenderTarget:

  final case class Published(image: FrameImage, dirtyRects: Option[List[PixelRect]])
  final case class Acquired(width: Int, height: Int, opaque: Boolean, image: FrameImage)

  private val publishedFrames = new AtomicReference(Vector.empty[Published])
  private val baseFrames      = new AtomicReference(Vector.empty[FrameImage])
  private val acquired        = new AtomicReference(Vector.empty[Acquired])
  private val overlays        = new AtomicReference(Vector.empty[List[CaretPaint]])
  private val geometries      = new AtomicReference(Vector.empty[FrameGeometry])

  val identityToken: Object = new Object

  def published: Vector[Published]            = publishedFrames.get()
  def baseOnly: Vector[FrameImage]            = baseFrames.get()
  def acquisitions: Vector[Acquired]          = acquired.get()
  def overlayCarets: Vector[List[CaretPaint]] = overlays.get()
  def frameGeometries: Vector[FrameGeometry]  = geometries.get()

  val caretCanvases: CaretCanvases = new SkiaCaretCanvases

  def geometry: SurfaceGeometry =
    SurfaceGeometry(logicalWidthPx, logicalHeightPx, scale, ScreenIdentity(identityToken))

  def acquireBaseImage(width: Int, height: Int, opaque: Boolean): FrameImage =
    val kept  = acquired.get().lastOption.filter(last => keepsItsImage && last.width == width && last.height == height)
    val image = kept.fold(FrameImage(width, height, opaque))(_.image)
    val _     = acquired.updateAndGet(_ :+ Acquired(width, height, opaque, image))
    image

  def onImageReady(image: FrameImage, dirtyRects: Option[List[PixelRect]]): Unit =
    val _ = publishedFrames.updateAndGet(_ :+ Published(image, dirtyRects))

  override def onFrameGeometry(geometry: FrameGeometry): Unit =
    val _ = geometries.updateAndGet(_ :+ geometry)

  def onBaseImageReady(image: FrameImage): Unit =
    val _ = baseFrames.updateAndGet(_ :+ image)

  /** The thumbs each frame handed over, in order. */
  val thumbs = new AtomicReference(Vector.empty[List[ThumbPaint]])

  def onThumbs(shown: List[ThumbPaint]): Unit =
    val _ = thumbs.updateAndGet(_ :+ shown)

  def onCursorOverlayReady(baseDirtyRects: Option[List[PixelRect]])(paintCarets: => List[CaretPaint]): Boolean =
    if publishedFrames.get().isEmpty && baseFrames.get().isEmpty then false
    else
      val _ = overlays.updateAndGet(_ :+ paintCarets)
      true
