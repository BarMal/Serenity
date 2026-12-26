package com.serenity.ui.renderer

import com.serenity.state.models.CaretStyle
import com.serenity.ui.color.RenderColor
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{FrameGeometry, PixelRect}
import com.serenity.ui.terminal.LayerPresenter

/** A caret to fill over a presented frame. `rect` is what a repaint of the caret has to cover; for a styled caret that
  * is wider than the rect the layout placed, which stays in `body`. A plain caret is `rect` alone.
  */
final case class CaretPaint(
    rect: PixelRect,
    color: RenderColor,
    style: CaretStyle = CaretStyle.Plain,
    body: Option[PixelRect] = None
)

object CaretPaint:

  def styled(body: PixelRect, color: RenderColor, style: CaretStyle): CaretPaint =
    if style.isPlain then CaretPaint(body, color)
    else CaretPaint(CaretGeometry.bounds(body, style), color, style, Some(body))

/** A scrollbar thumb to fill over a presented frame, in logical pixels. The frame a window keeps never holds it, so it
  * is filled as the frame is shown, beneath the carets.
  */
final case class ThumbPaint(rect: PixelRect, color: RenderColor):

  /** The device pixels the thumb covers at `scaleX` x `scaleY`: the ones a surface's own unsmoothed rect fill covers,
    * its edges rounded to the nearest device pixel and a half rounded up.
    */
  private[ui] def deviceRect(scaleX: Double, scaleY: Double): DeviceArea =
    def edge(logicalPx: Int, scale: Double): Int = math.floor(logicalPx * scale + 0.5).toInt
    val left                                     = edge(rect.xPx, scaleX)
    val top                                      = edge(rect.yPx, scaleY)
    DeviceArea(left, top, edge(rect.rightPx, scaleX) - left, edge(rect.bottomPx, scaleY) - top)

/** What a window fills over a frame as it shows it: the scrollbar thumbs and, over them, the carets. */
final case class FrameOverlay(thumbs: List[ThumbPaint], carets: List[CaretPaint])

object FrameOverlay:
  val Empty: FrameOverlay = FrameOverlay(Nil, Nil)

/** A size in the pixels of a screen. */
final case class DevicePixels(width: Int, height: Int)

/** What a target tells the renderer about the surface it paints: its size in logical pixels, the device scale between
  * those and the pixels it shows, and the identity that frames of one surface share their cached layers under.
  * `windowPixels` is what the window shows, where a whole number of logical pixels may leave some of it over.
  */
final case class SurfaceGeometry(
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    deviceScale: DeviceScale,
    identity: ScreenIdentity,
    windowPixels: Option[DevicePixels] = None
):
  def deviceWidthPx: Int  = SurfaceSizing.deviceImageDimension(logicalWidthPx, deviceScale.x)
  def deviceHeightPx: Int = SurfaceSizing.deviceImageDimension(logicalHeightPx, deviceScale.y)

/** Where the renderer paints a window's frames. A window system implements it; the renderer asks it for the surface to
  * draw into and hands the finished frame back, with no window-system type crossing the boundary.
  */
trait RenderTarget extends SurfaceView:

  /** What a backend that hosts a layer needs to find on the target; a target that hosts nothing has none. */
  def presentationSite: PresentationSite = PresentationSite.None

  /** Hands the target the layer a backend made, so it can give the layer the carets and the pointer cursor. */
  def attachLayerPresenter(presenter: LayerPresenter): Unit = ()

  /** The surfaces the cursor path records carets against, made by the backend that paints this target's frames. */
  def caretCanvases: CaretCanvases

  def acquireBaseImage(width: Int, height: Int, opaque: Boolean): FrameImage

  /** Publish a finished base frame, repainting only `dirtyRects` when the rest is known to match what is shown. */
  def onImageReady(image: FrameImage, dirtyRects: Option[List[PixelRect]]): Unit

  /** Publish a base frame whose repaint is left to the carets that follow it. */
  def onBaseImageReady(image: FrameImage): Unit

  /** Where the caret of the focused field is, or `None` while the document has the keyboard: the input method shows its
    * candidates there.
    */
  /** The scrollbar thumbs to fill, beneath the carets, over the frames this target presents from now on. */
  def onThumbs(thumbs: List[ThumbPaint]): Unit

  def onFieldCaret(caret: Option[PixelRect]): Unit = ()

  /** Where the frame being shown painted its text (#2971): what the input method and a screen reader ask. */
  def onFrameGeometry(geometry: FrameGeometry): Unit = ()

  /** Publish the carets to fill over the current base frame; false when there is no base frame to fill them over. */
  def onCursorOverlayReady(baseDirtyRects: Option[List[PixelRect]])(paintCarets: => List[CaretPaint]): Boolean

object RenderTarget:

  /** A base frame is repainted before the carets only when no caret is drawn over it. */
  def shouldRepaintBaseFrameBeforeCursorOverlay(cursorVisible: Boolean): Boolean =
    !cursorVisible
