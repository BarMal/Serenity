package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import com.serenity.FramePixels
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, PixelRect, ViewportSize}
import com.serenity.ui.renderer.{
  CaretCanvases,
  CaretPaint,
  FontSpec,
  FrameImage,
  RenderTarget,
  RendererCursorOverlay,
  ScreenIdentity,
  SurfaceGeometry,
  ThumbPaint
}
import com.serenity.ui.skia.{SkiaCaretCanvases, SkiaRasterSurfaceFactory}

/** A window with no window system behind it, for the frame rows to draw through the app's own frame path: it keeps one
  * image and hands it back for every frame, as the window's image pool does at a steady size, and fills the carets as
  * soon as a base frame has been published, as the window does. It keeps only the latest frame's results, so a row that
  * draws thousands of frames allocates nothing here per frame beyond what the window itself would.
  */
final private[perf] class HeadlessWindow(
    val metrics: CellMetrics,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: Double
) extends RenderTarget:

  private val identity  = ScreenIdentity(this)
  private val image     = new AtomicReference[Option[FrameImage]](None)
  private val published = new AtomicReference[Option[FrameImage]](None)
  private val carets    = new AtomicReference[List[CaretPaint]](Nil)

  val caretCanvases: CaretCanvases = new SkiaCaretCanvases

  def viewportSize: ViewportSize = metrics.viewportSize(logicalWidthPx, logicalHeightPx)

  def geometry: SurfaceGeometry =
    SurfaceGeometry(logicalWidthPx, logicalHeightPx, DeviceScale(scale, scale), identity)

  def acquireBaseImage(width: Int, height: Int, opaque: Boolean): FrameImage =
    image.get().filter(held => held.widthPx == width && held.heightPx == height) match
      case Some(held) => held
      case None =>
        val made = FrameImage(width, height, opaque)
        image.set(Some(made))
        made

  def onImageReady(frame: FrameImage, dirtyRects: Option[List[PixelRect]]): Unit = published.set(Some(frame))

  def onBaseImageReady(frame: FrameImage): Unit = published.set(Some(frame))

  def onThumbs(thumbs: List[ThumbPaint]): Unit = ()

  def onCursorOverlayReady(baseDirtyRects: Option[List[PixelRect]])(paintCarets: => List[CaretPaint]): Boolean =
    published.get().isDefined && {
      carets.set(paintCarets)
      true
    }

  /** Draws `state` through the app's frame path, the raster surface factory whose flush presents the changed area into
    * this window's image, then the carets over it, and returns the frame as shown.
    */
  def present(
    state: AppState,
    damage: Damage,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    uiMetrics: CellMetrics,
    caches: RenderCaches
  ): FramePixels =
    val _ = RendererCursorOverlay.renderWithCursorOverlay(
      state,
      this,
      codeFont,
      textFont,
      uiFont,
      uiMetrics,
      cursorColor = None,
      damage = damage,
      caches = caches,
      surfaces = SkiaRasterSurfaceFactory
    )
    shown

  /** The carets filled over the latest frame. */
  def lastCarets: List[CaretPaint] = carets.get()

  /** The latest frame as the window shows it, without its carets. */
  def shown: FramePixels = PresentedFrame(published.get().getOrElse(FrameImage(1, 1, opaque = true)))

private[perf] object HeadlessWindow:

  /** The laptop window the presenting frame rows draw into. */
  def laptop(
    cellMetrics: CellMetrics = LaptopFrameBenchmarks.cellMetrics,
    deviceScale: Double = LaptopFrameBenchmarks.DeviceScale
  ): HeadlessWindow =
    HeadlessWindow(
      cellMetrics,
      LaptopFrameBenchmarks.LogicalWidthPx,
      LaptopFrameBenchmarks.LogicalHeightPx,
      deviceScale
    )

/** The pixels of a presented window image, read the way the frame rows and pixel specs read a frame: an opaque image's
  * alpha bits mean nothing, so they read as opaque, as a Skia frame reads back.
  */
final private[perf] case class PresentedFrame(image: FrameImage) extends FramePixels:
  def widthPx: Int                          = image.widthPx
  def heightPx: Int                         = image.heightPx
  def rgbAt(x: Int, y: Int): Int            = Opaque | image.argb(y * image.widthPx + x)
  def stamp(x: Int, y: Int, rgb: Int): Unit = image.argb(y * image.widthPx + x) = rgb
  def rgbPixels: Array[Int]                 = image.argb.map(Opaque | _)
  def fill(rgb: Int): Unit                  = java.util.Arrays.fill(image.argb, rgb)

  private val Opaque = 0xff000000

  def blit(source: FramePixels, x: Int, y: Int, width: Int, height: Int): Unit =
    (y until y + height).foreach(row => (x until x + width).foreach(col => stamp(col, row, source.rgbAt(col, row))))
