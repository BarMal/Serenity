package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, CornerRounding, PixelRect, RoundedCorners}
import com.serenity.ui.renderer.{CornerUnderlay, PanelOutlineDrawing, VerticalInk}
import org.jetbrains.skia.{BlendMode, Canvas, ClipMode, Paint, PaintMode, PaintStrokeCap, PaintStrokeJoin, RRect, Rect}

/** [[PanelOutlineDrawing]] for [[SkiaRenderSurface]]: the square outline and clip come from the surface itself, the
  * rounded ones are drawn here on its canvas.
  */
final private[skia] class SkiaRoundedOutlines(
    flat: SkiaExcludedPixels,
    canvas: Canvas,
    metrics: CellMetrics,
    argbOf: RenderColor => Int,
    recordPaint: (Double, Double, Double, Double, Double) => Unit,
    userClipDepth: AtomicInteger,
    deviceScaleX: Double,
    deviceScaleY: Double
) extends PanelOutlineDrawing:

  // The surface's other shapes are not anti-aliased; rounded outlines are, so they get a paint of their own.
  private val roundedStroke = Paint()
  roundedStroke.setAntiAlias(true)
  roundedStroke.setMode(PaintMode.STROKE)
  roundedStroke.setStrokeCap(PaintStrokeCap.SQUARE)
  roundedStroke.setStrokeJoin(PaintStrokeJoin.MITER)

  private val roundedFill = Paint()
  roundedFill.setAntiAlias(true)

  private val underlayFill = Paint()
  underlayFill.setAntiAlias(false)

  /** In logical pixels: a 512th of a device pixel at 2x, far from any pixel centre at any scale a window uses. */
  private val ClipInsetPx = 1f / 1024f

  /** Runs `draw` clipped to the box `px, py, pw, ph`, so an anti-aliased rounded shape cannot leave coverage outside
    * it. Skia's GPU rounded-rect drawing covers a few percent of the pixel row beside a straight edge where a corner
    * meets it, and over pixels a frame keeps that coverage builds up frame after frame (#2908). A clip that is not
    * anti-aliased does not stop it, on the box or a hair inside it: it lands on whole pixels, the box's own. An
    * anti-aliased clip a hair inside the box covers nothing outside it and all but a 512th of each pixel within, the
    * same in every frame.
    */
  private def withinBox(px: Float, py: Float, pw: Float, ph: Float)(draw: => Unit): Unit =
    val saved = canvas.save()
    try
      val _ = canvas.clipRect(
        Rect.Companion.makeLTRB(px + ClipInsetPx, py + ClipInsetPx, px + pw - ClipInsetPx, py + ph - ClipInsetPx),
        ClipMode.INTERSECT,
        true
      )
      draw
    finally
      val _ = canvas.restoreToCount(saved)

  def strokeRect(x: Int, y: Int, width: Int, height: Int, color: RenderColor, strokeWidth: Float): Unit =
    flat.strokeRect(x, y, width, height, color, strokeWidth)

  def withRectClip(x: Int, y: Int, width: Int, height: Int)(render: => Unit): Unit =
    flat.withRectClip(x, y, width, height)(render)

  override def withPixelClip(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int)(render: => Unit): Unit =
    flat.withPixelClip(xPx, yPx, widthPx, heightPx)(render)

  override def withoutPixels(kept: List[PixelRect])(render: => Unit): Unit = flat.withoutPixels(kept)(render)

  override def withClearedPixels(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int, color: RenderColor)(
    render: => Unit
  ): Unit = flat.withClearedPixels(xPx, yPx, widthPx, heightPx, color)(render)

  override def keepsOffPixels: Boolean = flat.keepsOffPixels

  override def inkOf(render: => Unit): VerticalInk = flat.inkOf(render)

  /** Skia's per-corner radii run top-left, top-right, bottom-right, bottom-left. */
  private def roundedRect(
    x: Float,
    y: Float,
    width: Float,
    height: Float,
    radius: Float,
    corners: RoundedCorners
  ): RRect =
    def r(rounded: Boolean): Float = if rounded then radius else 0f
    RRect.Companion.makeComplexXYWH(
      x,
      y,
      width,
      height,
      Array(r(corners.topLeft), r(corners.topRight), r(corners.bottomRight), r(corners.bottomLeft))
    )

  override def fillRoundRect(
    x: Int,
    y: Int,
    width: Int,
    height: Int,
    corners: RoundedCorners,
    radiusPx: Int,
    color: RenderColor,
    underlay: CornerUnderlay
  ): Boolean =
    val pw     = width * metrics.charWidth
    val ph     = height * metrics.lineHeight
    val radius = CornerRounding.effectiveRadiusPx(radiusPx, pw, ph)
    val rounds = radius > 0 && corners.any
    if rounds then
      val px = metrics.toPixelX(x)
      val py = metrics.toPixelY(y)
      recordPaint(px.toDouble, py.toDouble, pw.toDouble, ph.toDouble, 1.0)
      flat.awayFromKept(px.toFloat, py.toFloat, (px + pw).toFloat, (py + ph).toFloat):
        restoreUnderlay(px, py, pw, ph, radius, corners, underlay)
        roundedFill.setBlendMode(BlendMode.SRC_OVER)
        roundedFill.setColor(argbOf(color))
        val (left, top)     = (onPixel(px, deviceScaleX), onPixel(py, deviceScaleY))
        val (right, bottom) = (onPixel(px + pw, deviceScaleX), onPixel(py + ph, deviceScaleY))
        withinBox(left, top, right - left, bottom - top):
          val _ = canvas.drawRRect(
            roundedRect(left, top, right - left, bottom - top, radius.toFloat, corners),
            roundedFill
          )
    rounds

  /** `edgePx` moved to the device pixel a square fill ends on. Part of a pixel would be blended again with each repaint
    * over pixels a frame keeps, and come out darker than the first time (#3401).
    */
  private def onPixel(edgePx: Int, scale: Double): Float =
    (math.floor(edgePx * scale + 0.5) / scale).toFloat

  /** Each rounded corner's square, painted with what a cold frame has there, before the fill's fringe goes over it. */
  private def restoreUnderlay(
    px: Int,
    py: Int,
    pw: Int,
    ph: Int,
    radius: Int,
    corners: RoundedCorners,
    underlay: CornerUnderlay
  ): Unit =
    def restore(rounded: Boolean, under: Option[RenderColor], x: Int, y: Int): Unit =
      for color <- under if rounded do
        underlayFill.setColor(argbOf(color))
        val _ = canvas.drawRect(
          Rect.Companion.makeLTRB(x.toFloat, y.toFloat, (x + radius).toFloat, (y + radius).toFloat),
          underlayFill
        )
    restore(corners.topLeft, underlay.topLeft, px, py)
    restore(corners.topRight, underlay.topRight, px + pw - radius, py)
    restore(corners.bottomRight, underlay.bottomRight, px + pw - radius, py + ph - radius)
    restore(corners.bottomLeft, underlay.bottomLeft, px, py + ph - radius)

  private def pixelArea(x: Int, y: Int, width: Int, height: Int): PixelRect =
    PixelRect(metrics.toPixelX(x), metrics.toPixelY(y), width * metrics.charWidth, height * metrics.lineHeight)

  override def strokeRoundRect(
    x: Int,
    y: Int,
    width: Int,
    height: Int,
    corners: RoundedCorners,
    radiusPx: Int,
    color: RenderColor,
    strokeWidth: Float
  ): Unit =
    strokeRoundPixelRect(pixelArea(x, y, width, height), corners, radiusPx, color, strokeWidth)

  override def strokeRoundPixelRect(
    area: PixelRect,
    corners: RoundedCorners,
    radiusPx: Int,
    color: RenderColor,
    strokeWidth: Float
  ): Unit =
    val PixelRect(px, py, pw, ph) = area
    val radius                    = CornerRounding.effectiveRadiusPx(radiusPx, pw, ph)
    if radius == 0 || !corners.any then flat.strokePixelRect(area, color, strokeWidth)
    else
      val inset = math.ceil(strokeWidth / 2).toInt
      recordPaint(px.toDouble, py.toDouble, pw.toDouble, ph.toDouble, 2.0 * strokeWidth + 1.0)
      roundedStroke.setBlendMode(BlendMode.SRC_OVER)
      roundedStroke.setColor(argbOf(color))
      roundedStroke.setStrokeWidth(strokeWidth)
      flat.awayFromKept(px.toFloat, py.toFloat, (px + pw).toFloat, (py + ph).toFloat):
        withinBox(px.toFloat, py.toFloat, pw.toFloat, ph.toFloat):
          val _ = canvas.drawRRect(
            roundedRect(
              (px + inset).toFloat,
              (py + inset).toFloat,
              (pw - 2 * inset).toFloat,
              (ph - 2 * inset).toFloat,
              (radius - inset).max(0).toFloat,
              corners
            ),
            roundedStroke
          )

  override def withRoundRectClip(x: Int, y: Int, width: Int, height: Int, corners: RoundedCorners, radiusPx: Int)(
    render: => Unit
  ): Unit =
    val area = pixelArea(x, y, width, height)
    if !rounds(area, corners, radiusPx) then render else roundClipped(area, corners, radiusPx)(render)

  override def withRoundPixelClip(area: PixelRect, corners: RoundedCorners, radiusPx: Int)(render: => Unit): Unit =
    if !rounds(area, corners, radiusPx) then withPixelClip(area.xPx, area.yPx, area.widthPx, area.heightPx)(render)
    else roundClipped(area, corners, radiusPx)(render)

  private def rounds(area: PixelRect, corners: RoundedCorners, radiusPx: Int): Boolean =
    corners.any && CornerRounding.effectiveRadiusPx(radiusPx, area.widthPx, area.heightPx) > 0

  private def roundClipped(area: PixelRect, corners: RoundedCorners, radiusPx: Int)(render: => Unit): Unit =
    val saved = canvas.save()
    userClipDepth.incrementAndGet()
    try
      val _ = canvas.clipRRect(
        roundedRect(
          area.xPx.toFloat,
          area.yPx.toFloat,
          area.widthPx.toFloat,
          area.heightPx.toFloat,
          CornerRounding.effectiveRadiusPx(radiusPx, area.widthPx, area.heightPx).toFloat,
          corners
        ),
        ClipMode.INTERSECT,
        true
      )
      render
    finally
      userClipDepth.decrementAndGet()
      val _ = canvas.restoreToCount(saved)
