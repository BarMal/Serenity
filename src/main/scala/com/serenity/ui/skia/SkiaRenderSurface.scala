package com.serenity.ui.skia

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.LabelAnchor.isWhole
import com.serenity.ui.renderer.{
  CellRuns,
  Effects,
  FontSpec,
  PaintedPixels,
  PanelOutlineDrawing,
  PixelCopying,
  PixelDrawing,
  PixelLifting,
  RenderSurface,
  RendererHighlights,
  ScreenIdentity,
  StyledFontCache,
  SurfaceActivity,
  SurfaceContentIdentity,
  SurfaceSizing,
  TextDrawing
}
import com.serenity.ui.theme.TextStyle
import org.jetbrains.skia.{BlendMode, Canvas, Font, Paint, PaintMode, PaintStrokeCap, PaintStrokeJoin, Rect, Surface}

/** A [[RenderSurface]] that draws with Skia onto a `Canvas`.
  *
  * Coordinates and geometry: cell units through [[CellMetrics]], logical pixels for runs and fills, and a device scale
  * applied once to the canvas. Text is positioned by the caller run by run, from the advances layout measured with AWT,
  * so Skia only has to draw the glyphs of the same font at the x it is handed; [[SkiaFontCache]] makes the Skia font
  * match the AWT one.
  *
  * What Skia does not offer here is declared rather than faked. Modals and panels have no layer image of their own
  * (routing each through a `BufferedImage` would cost the GPU path its point), so they are painted straight into the
  * canvas. Content persistence and [[PixelCopying]] need pixels that outlive a frame, which a window's GPU canvas
  * lacks, so they exist only over a retained raster [[Surface]] ([[SkiaRenderSurface.retaining]]).
  *
  * Threading is that of the render pool: one thread draws a frame, and `onFlush` is called once when it ends.
  */
final class SkiaRenderSurface(
    protected val canvas: Canvas,
    metrics: CellMetrics,
    font: FontSpec,
    onFlush: () => Unit,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    deviceScaleX: Double = 1.0,
    deviceScaleY: Double = 1.0,
    retainedSurface: Option[Surface] = None,
    opaque: Boolean = true,
    screenIdentityOverride: Option[ScreenIdentity] = None,
    caches: SkiaTextCaches,
    styledFonts: StyledFontCache,
    override val activity: SurfaceActivity = SurfaceActivity(),
    changes: Option[ChangeRecorder] = None,
    keepsContent: Boolean = true,
    contentOwner: Option[AnyRef] = None
) extends RenderSurface
    with TextDrawing
    with PixelDrawing
    with Effects
    with SkiaExcludedPixels
    with SkiaInkReach
    with PixelCopying:
  import SkiaRenderSurface.*
  import caches.{fonts, inks, shapedText}

  def text: TextDrawing                                   = this
  def pixels: PixelDrawing                                = this
  override def effects: Option[Effects]                   = Some(this)
  override def panelOutlines: Option[PanelOutlineDrawing] = Some(roundedOutlines)

  override def addressesPixels: Boolean = true

  override def pixelCopying: Option[PixelCopying] =
    retainedSurface.filter(_ => isWhole(deviceScaleX) && isWhole(deviceScaleY)).map(_ => this)

  private val lifting =
    retainedSurface.map(kept =>
      SkiaPixelLifting(
        kept,
        deviceScaleX,
        deviceScaleY,
        area =>
          painted.forgetClear()
          changes.foreach(_.painted(area))
      )
    )

  override def pixelLifting: Option[PixelLifting] = lifting

  private val phases = changes.fold(new PresentPhases)(_.phases)

  override def screenIdentity: ScreenIdentity = screenIdentityOverride.getOrElse(super.screenIdentity)

  override def persistentContentKey: Option[SurfaceContentIdentity] =
    retainedSurface.filter(_ => keepsContent).map(surface => SurfaceContentIdentity(contentOwner.getOrElse(surface)))

  private val effectiveWidthPx  = logicalWidthPx.max(1)
  private val effectiveHeightPx = logicalHeightPx.max(1)
  private val cellGridWidthPx   = (effectiveWidthPx / metrics.charWidth) * metrics.charWidth
  private val cellGridHeightPx  = (effectiveHeightPx / metrics.lineHeight) * metrics.lineHeight

  private val baseSaveCount = canvas.save()
  val _                     = canvas.scale(deviceScaleX.toFloat, deviceScaleY.toFloat)

  private val fill       = Paint()
  private val glyphs     = Paint()
  private val stroke     = Paint()
  private val stripPaint = Paint()
  fill.setAntiAlias(false)
  glyphs.setAntiAlias(true)
  stroke.setAntiAlias(false)
  stripPaint.setAntiAlias(false)
  stripPaint.setBlendMode(BlendMode.SRC_OVER)
  stroke.setMode(PaintMode.STROKE)
  stroke.setStrokeCap(PaintStrokeCap.SQUARE)
  stroke.setStrokeJoin(PaintStrokeJoin.MITER)

  private val fgRef                   = AtomicInteger(RenderColor.White.argb)
  private val bgRef                   = AtomicInteger(RenderColor.Black.argb)
  private val baseFontRef             = AtomicReference(font)
  private val currentFontRef          = AtomicReference(font)
  private val alphaRef                = AtomicInteger(OpaqueAlpha)
  private val logicalPixelRowOverride = AtomicReference[Option[(Int, Int)]](None)

  private val translation   = AtomicReference((0.0, 0.0))
  private val painted       = PaintedPixels()
  private val underlineRef  = AtomicBoolean(false)
  private val shadowRef     = AtomicBoolean(false)
  private val userClipDepth = AtomicInteger(0)
  private val pixelMover =
    SkiaPixelMover(canvas, retainedSurface, changes, phases, deviceScaleX, deviceScaleY, userClipDepth)

  override def setFont(newFont: FontSpec): Unit =
    baseFontRef.set(newFont)
    currentFontRef.set(newFont)

  override def measuresText: Boolean = true

  def setForegroundColor(color: RenderColor): Unit = fgRef.set(color.argb)
  def setBackgroundColor(color: RenderColor): Unit = bgRef.set(color.argb)
  def getBackgroundColor: RenderColor              = background

  private def foreground: RenderColor = RenderColor.fromArgb(fgRef.get())
  private def background: RenderColor = RenderColor.fromArgb(bgRef.get())

  /** `argb` with this frame's translucency (see [[setAlpha]]) applied to its own alpha. */
  private def blended(argb: Int): Int =
    val scale = alphaRef.get()
    if scale == OpaqueAlpha then argb else (((argb >>> 24) * scale / OpaqueAlpha) << 24) | (argb & 0x00ffffff)

  private def argbOf(color: RenderColor): Int = blended(color.argb)

  private def filled(color: RenderColor): Paint =
    fill.setBlendMode(BlendMode.SRC_OVER)
    fill.setColor(blended(color.argb))
    fill

  private def paintRect(area: Rect, paint: Paint): Unit =
    val grow = if paint.getMode == PaintMode.STROKE then 2.0 * paint.getStrokeWidth + 1.0 else 0.0
    recordPaint(area.getLeft, area.getTop, area.getWidth, area.getHeight, grow)
    awayFromKept(area.getLeft, area.getTop, area.getRight, area.getBottom)(canvas.drawRect(area, paint): Unit)

  /** Counts a draw of this box and tells the frame's record where it is, `growPx` wider on every side. */
  private def recordPaint(xPx: Double, yPx: Double, widthPx: Double, heightPx: Double, growPx: Double = 0.0): Unit =
    countRaster(widthPx, heightPx)
    recordChange(xPx, yPx, widthPx, heightPx, growPx)
    inked(yPx - growPx, yPx + heightPx + growPx)

  private def countRaster(widthPx: Double, heightPx: Double): Unit =
    activity.rasterised(math.round(widthPx.max(0.0) * deviceScaleX * heightPx.max(0.0) * deviceScaleY))

  /** Tells the frame's record where this surface is about to paint, in the coordinates it paints in now. */
  private def recordChange(xPx: Double, yPx: Double, widthPx: Double, heightPx: Double, growPx: Double = 0.0): Unit =
    changes.foreach { recorder =>
      val (shiftX, shiftY) = translation.get()
      recorder.painted(xPx + shiftX, yPx + shiftY, widthPx, heightPx, growPx)
    }

  /** A run of text: its box, a line more to each side, and a quarter of a line above and below. A glyph's ink can spill
    * a few pixels into the band beside its row, which is why [[DirtyLineDiff.dilate]] redraws the neighbours of a dirty
    * row, and no further.
    */
  private def recordText(xPx: Double, yPx: Double, widthPx: Double, lineHeightPx: Int): Unit =
    countRaster(widthPx, lineHeightPx.toDouble)
    recordChange(xPx - lineHeightPx, yPx - lineHeightPx / 4.0, widthPx + 2.0 * lineHeightPx, lineHeightPx * 1.5)

  private lazy val roundedOutlines =
    SkiaRoundedOutlines(this, canvas, metrics, argbOf, recordPaint(_, _, _, _, _), userClipDepth)

  private def restoreTo(saveCount: Int): Unit =
    val _ = canvas.restoreToCount(saveCount)

  private def rect(x: Float, y: Float, width: Float, height: Float): Rect =
    Rect.Companion.makeLTRB(x, y, x + width, y + height)

  /** Fill `px, py, pw, ph` with `color`, making the pixels exactly `color` even when it is fully transparent (alpha 0,
    * the "use the desktop's own backdrop" sentinel, #1240), which a source-over fill would leave untouched. A surface
    * with no alpha of its own shows black through a transparent pixel, so it gets that black.
    */
  private def fillBackground(color: RenderColor, px: Int, py: Int, pw: Int, ph: Int): Unit =
    if color.alpha == 0 then
      fill.setBlendMode(BlendMode.SRC)
      fill.setColor(if opaque then OpaqueBlack else 0)
      paintRect(rect(px.toFloat, py.toFloat, pw.toFloat, ph.toFloat), fill)
      fill.setBlendMode(BlendMode.SRC_OVER)
    else paintRect(rect(px.toFloat, py.toFloat, pw.toFloat, ph.toFloat), filled(color))

  override def clearViewport(color: RenderColor): Unit =
    setBackgroundColor(color)
    fillBackground(background, 0, 0, effectiveWidthPx, effectiveHeightPx)
    painted.cleared(
      background,
      scala.collection.immutable.List(PixelRect(0, 0, effectiveWidthPx, effectiveHeightPx)),
      clipped = userClipDepth.get() > 0
    )

  override def clearViewportExcept(color: RenderColor, preserved: scala.collection.immutable.List[PixelRect]): Unit =
    if preserved.isEmpty then clearViewport(color)
    else
      setBackgroundColor(color)
      val fill      = background
      val uncovered = PixelRect.uncoveredWithin(PixelRect(0, 0, effectiveWidthPx, effectiveHeightPx), preserved)
      uncovered.foreach(area => fillBackground(fill, area.xPx, area.yPx, area.widthPx, area.heightPx))
      painted.cleared(fill, uncovered, clipped = userClipDepth.get() > 0)

  override def drawRunPx(
    xPx: Float,
    yPx: Int,
    bgWidthPx: Float,
    lineHeightPx: Int,
    ascentPx: Int,
    s: String,
    clipGlyphToRun: Boolean = false
  ): Unit =
    paintRun(xPx, yPx, bgWidthPx, lineHeightPx, ascentPx, s.nonEmpty, clipGlyphToRun) {
      drawText(s, 0, s.length, xPx, (yPx + ascentPx).toFloat)
    }

  override def drawShapedRunPx(
    xPx: Float,
    yPx: Int,
    bgWidthPx: Float,
    lineHeightPx: Int,
    ascentPx: Int,
    stretch: String,
    from: Int,
    until: Int,
    clipGlyphToRun: Boolean = false
  ): Unit =
    paintRun(xPx, yPx, bgWidthPx, lineHeightPx, ascentPx, from < until, clipGlyphToRun) {
      val face = fonts.faceFor(currentFontRef.get())
      val shaped =
        activity.counting(shapedText)(shapedText.stretchOf(stretch, face.font))
      glyphsOn((yPx + ascentPx).toFloat).foreach(shaped.addInk(from, until, glyphInkOf(face), _))
      shaped.draw(canvas, from, until, xPx, (yPx + ascentPx).toFloat, glyphPaint())
    }

  override def withFallbackFamily(family: String, ligaturesOn: Boolean)(draw: => Unit): Unit =
    val surfaceFont = currentFontRef.get()
    currentFontRef.set(styledFonts.fallbackSpecFor(surfaceFont, family, ligaturesOn))
    try draw
    finally currentFontRef.set(surfaceFont)

  override def shapesStretchesOf(text: String): Boolean =
    SkiaShapedTextCache.worthShaping(baseFontRef.get(), text)

  /** Draws `s[from, until)` with its first glyph at `x`, shaped when the font or the text asks for it. */
  private def drawText(s: String, from: Int, until: Int, x: Float, baseline: Float): Unit =
    val face = fonts.faceFor(currentFontRef.get())
    val ink  = glyphPaint()
    if SkiaShapedTextCache.worthShaping(currentFontRef.get(), s) then
      val shaped = activity.counting(shapedText)(shapedText.stretchOf(s, face.font))
      glyphsOn(baseline).foreach(shaped.addInk(from, until, glyphInkOf(face), _))
      shaped.draw(canvas, from, until, x, baseline, ink)
    else
      glyphsOn(baseline).foreach(onto => face.characterInk.addAll(onto, s, from, until))
      val _ = canvas.drawString(s.substring(from, until), x, baseline, face.font, ink)

  /** The ink table of each font a stretch drawn in `face` uses: the face's own, or the cache's for a fallback. */
  private def glyphInkOf(face: SkiaFace)(font: Font): InkTable =
    if font eq face.font then face.glyphInk else fonts.glyphInkOf(font)

  /** The colour goes in as a shader, which keeps the paint's own alpha at full: see [[SkiaInkCache]]. */
  private def glyphPaint(): Paint =
    glyphs.setBlendMode(BlendMode.SRC_OVER)
    glyphs.setColor(OpaqueBlack)
    glyphs.setShader(inks.shaderOf(blended(fgRef.get())))
    glyphs

  private def paintRun(
    xPx: Float,
    yPx: Int,
    bgWidthPx: Float,
    lineHeightPx: Int,
    ascentPx: Int,
    hasText: Boolean,
    clipGlyphToRun: Boolean
  )(drawGlyphs: => Unit): Unit =
    val boundedLeft   = runLeft(xPx)
    val boundedRight  = runRight(xPx, bgWidthPx)
    val boundedTop    = runTop(yPx)
    val boundedBottom = runBottom(yPx, lineHeightPx)

    if boundedLeft < boundedRight && boundedTop < boundedBottom then
      activity.runDrawn()
      val boundedWidth  = boundedRight - boundedLeft
      val boundedHeight = boundedBottom - boundedTop
      if painted.needsBackground(boundedLeft, boundedTop, boundedRight, boundedBottom, background) then
        fillBackground(background, boundedLeft, boundedTop, boundedWidth, boundedHeight)
        painted.ranOver(boundedLeft, boundedTop, boundedRight, boundedBottom)
      if hasText then
        recordText(boundedLeft.toDouble, yPx.toDouble, boundedWidth.toDouble, lineHeightPx)
        val saved = canvas.save()
        try
          if clipGlyphToRun then clipTo(boundedLeft, boundedTop, boundedWidth, boundedHeight)
          else clipTo(0, 0, cellGridWidthPx, cellGridHeightPx)
          awayFromKept(boundedLeft.toFloat, boundedTop.toFloat, boundedRight.toFloat, boundedBottom.toFloat)(
            drawShadowed(boundedLeft, boundedTop, boundedWidth, boundedHeight)(drawGlyphs)
          )
        finally restoreTo(saved)
        drawRules(boundedLeft, boundedWidth, yPx + ascentPx)
        painted.ranOver(boundedLeft, boundedTop, boundedRight, boundedBottom)

  /** A shadowed run's glyphs are drawn once more first, as [[SkiaTextShadow]] has them. */
  private def drawShadowed(left: Int, top: Int, width: Int, height: Int)(drawGlyphs: => Unit): Unit =
    if shadowRef.get() then SkiaTextShadow.pass(canvas, fgRef, deviceScaleX)(left, top, width, height)(drawGlyphs)
    drawGlyphs

  private def clipTo(x: Int, y: Int, width: Int, height: Int): Unit =
    val _ = canvas.clipRect(rect(x.toFloat, y.toFloat, width.toFloat, height.toFloat), false)

  private def runLeft(xPx: Float): Int = math.floor(xPx.toDouble).toInt.max(0).min(cellGridWidthPx)

  private def runRight(xPx: Float, bgWidthPx: Float): Int =
    math.ceil((xPx + bgWidthPx).toDouble).toInt.max(0).min(cellGridWidthPx)

  private def runTop(yPx: Int): Int = yPx.max(0).min(cellGridHeightPx)

  private def runBottom(yPx: Int, lineHeightPx: Int): Int = (yPx + lineHeightPx).max(0).min(cellGridHeightPx)

  /** Underline and strikethrough are rules under or through the run rather than font attributes, which Skia has none
    * of; each is never thinner than one device pixel.
    */
  private def drawRules(leftPx: Int, widthPx: Int, baselinePx: Int): Unit =
    if widthPx > 0 then
      val current = currentFontRef.get()
      val face    = fonts.faceFor(current)
      if underlineRef.get() then drawRule(leftPx, widthPx, baselinePx, face.underline)
      face.strikethrough.foreach(drawRule(leftPx, widthPx, baselinePx, _))

  private def drawRule(leftPx: Int, widthPx: Int, baselinePx: Int, rule: TextRule): Unit =
    val thickness = rule.thicknessPx.max((1.0 / deviceScaleY).toFloat)
    paintRect(rect(leftPx.toFloat, baselinePx + rule.offsetPx, widthPx.toFloat, thickness), filled(foreground))

  def putString(x: Int, y: Int, s: String): Unit =
    if s.nonEmpty then
      val px    = metrics.toPixelX(x)
      val py    = pixelYForRow(y)
      val width = CellRuns.cellsIn(s) * metrics.charWidth
      fillBackground(background, px, py, width, metrics.lineHeight)
      painted.touched(px, py, width, metrics.lineHeight)
      recordText(px.toDouble, py.toDouble, width.toDouble, metrics.lineHeight)
      awayFromKept(px.toFloat, py.toFloat, (px + width).toFloat, (py + metrics.lineHeight).toFloat):
        CellRuns.pieces(s).foreach { (cell, piece) =>
          drawText(piece, 0, piece.length, (px + cell * metrics.charWidth).toFloat, (py + metrics.ascent).toFloat)
        }
      drawRules(px, width, py + metrics.ascent)

  def fillRect(x: Int, y: Int, width: Int, height: Int, char: Char): Unit =
    val px = metrics.toPixelX(x)
    val py = pixelYForRow(y)
    val pw = width * metrics.charWidth
    val ph = height * metrics.lineHeight
    fillBackground(background, px, py, pw, ph)
    painted.touched(px, py, pw, ph)
    if char != ' ' then
      countRaster(pw.toDouble, ph.toDouble)
      recordChange(
        px - metrics.charWidth,
        py - metrics.lineHeight,
        pw + 2 * metrics.charWidth,
        ph + 2 * metrics.lineHeight
      )
      val glyph = char.toString
      awayFromKept(px.toFloat, py.toFloat, (px + pw).toFloat, (py + ph).toFloat):
        (0 until height).foreach { row =>
          (0 until width).foreach { col =>
            drawText(
              glyph,
              0,
              1,
              metrics.toPixelX(x + col).toFloat,
              (metrics.toPixelY(y + row) + metrics.ascent).toFloat
            )
          }
        }

  override def withLogicalPixelRow(cellRow: Int, pixelY: Int)(render: => Unit): Unit =
    val previous = logicalPixelRowOverride.getAndSet(Some(cellRow -> pixelY))
    try render
    finally logicalPixelRowOverride.set(previous)

  override protected def translationPx: (Double, Double) = translation.get()

  override protected def extentPx: (Int, Int) = (logicalWidthPx, logicalHeightPx)

  override def withPixelTranslation(xPx: Double, yPx: Double)(render: => Unit): Unit =
    val saved    = canvas.save()
    val previous = translation.getAndUpdate((shiftX, shiftY) => (shiftX + xPx, shiftY + yPx))
    try
      val _ = canvas.translate(xPx.toFloat, yPx.toFloat)
      painted.withTranslation(xPx, yPx)(render)
    finally
      translation.set(previous)
      restoreTo(saved)

  private def pixelYForRow(row: Int): Int =
    logicalPixelRowOverride
      .get()
      .collect { case (cellRow, pixelY) if cellRow == row => pixelY }
      .getOrElse(metrics.toPixelY(row))

  def enableStyle(style: TextStyle): Unit =
    underlineRef.set(style.isUnderlined)
    shadowRef.set(style.isShadowed)
    currentFontRef.set(styledFonts.specFor(baseFontRef.get(), style))

  def disableStyle(style: TextStyle): Unit =
    underlineRef.set(false)
    shadowRef.set(false)
    currentFontRef.set(baseFontRef.get())

  override def setAlpha(alpha: Float): Unit =
    val clamped = alpha.max(0f).min(1f)
    painted.setTranslucent(clamped < 1f)
    alphaRef.set(math.round(clamped * OpaqueAlpha))

  override def strokeRect(x: Int, y: Int, width: Int, height: Int, color: RenderColor, strokeWidth: Float): Unit =
    val px    = metrics.toPixelX(x)
    val py    = metrics.toPixelY(y)
    val pw    = width * metrics.charWidth
    val ph    = height * metrics.lineHeight
    val inset = math.ceil(strokeWidth / 2).toInt
    painted.touched(px, py, pw, ph)
    stroke.setBlendMode(BlendMode.SRC_OVER)
    stroke.setColor(argbOf(color))
    stroke.setStrokeWidth(strokeWidth)
    paintRect(
      rect((px + inset).toFloat, (py + inset).toFloat, (pw - 2 * inset).toFloat, (ph - 2 * inset).toFloat),
      stroke
    )

  override def withRectClip(x: Int, y: Int, width: Int, height: Int)(render: => Unit): Unit =
    val area = metrics.pixelRect(x, y, width, height)
    withPixelClip(area.xPx, area.yPx, area.widthPx, area.heightPx)(render)

  override def withPixelClip(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int)(render: => Unit): Unit =
    val saved = canvas.save()
    userClipDepth.incrementAndGet()
    try
      clipTo(xPx, yPx, widthPx, heightPx)
      render
    finally
      userClipDepth.decrementAndGet()
      restoreTo(saved)

  override def fillPixelRect(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int, color: RenderColor): Unit =
    painted.touched(xPx, yPx, widthPx.max(1), heightPx.max(1))
    paintRect(
      rect(xPx.toFloat, yPx.toFloat, widthPx.max(1).toFloat, heightPx.max(1).toFloat),
      filled(color)
    )

  /** One path of all the rects and one draw into Skia, not a native call each. The frame's record still gets each. */
  override def fillPixelRects(rects: IArray[Int], color: RenderColor): Unit =
    if rects.length >= 4 then
      (0 until rects.length by 4).foreach { i =>
        val widthPx  = rects(i + 2).max(1)
        val heightPx = rects(i + 3).max(1)
        painted.touched(rects(i), rects(i + 1), widthPx, heightPx)
        recordPaint(rects(i).toDouble, rects(i + 1).toDouble, widthPx.toDouble, heightPx.toDouble)
      }
      val (left, top, right, bottom) =
        (0 until rects.length by 4).foldLeft((Int.MaxValue, Int.MaxValue, Int.MinValue, Int.MinValue)) {
          case ((l, t, r, b), i) =>
            (
              l.min(rects(i)),
              t.min(rects(i + 1)),
              r.max(rects(i) + rects(i + 2).max(1)),
              b.max(rects(i + 1) + rects(i + 3).max(1))
            )
        }
      awayFromKept(left.toFloat, top.toFloat, right.toFloat, bottom.toFloat)(
        RectPath.fill(canvas, rects, filled(color))
      )

  /** One image draw from the squiggle's painted strip, instead of a path of its segments (#2489). The bookkeeping is
    * the segments' own, as [[fillPixelRects]] keeps it for them.
    */
  override def fillSquiggle(
    startXPx: Int,
    widthPx: Int,
    topPx: Int,
    amplitude: Int,
    clipBottomPx: Int,
    color: RenderColor
  ): Unit =
    val rects = RendererHighlights.squiggleRects(startXPx, widthPx, topPx, amplitude, clipBottomPx)
    if rects.nonEmpty then
      (0 until rects.length by 4).foreach { i =>
        painted.touched(rects(i), rects(i + 1), rects(i + 2), rects(i + 3))
        recordPaint(rects(i).toDouble, rects(i + 1).toDouble, rects(i + 2).toDouble, rects(i + 3).toDouble)
      }
      val (left, top, right, bottom) =
        (0 until rects.length by 4).foldLeft((Int.MaxValue, Int.MaxValue, Int.MinValue, Int.MinValue)) {
          case ((l, t, r, b), i) =>
            (l.min(rects(i)), t.min(rects(i + 1)), r.max(rects(i) + rects(i + 2)), b.max(rects(i + 1) + rects(i + 3)))
        }
      val strip   = caches.squiggles.stripFor(amplitude, blended(color.argb))
      val rows    = (bottom - topPx).toFloat
      val drawnPx = right - startXPx
      awayFromKept(left.toFloat, top.toFloat, right.toFloat, bottom.toFloat)(
        (0 until drawnPx by SkiaSquiggleTiles.StripWidthPx).foreach { chunkStartPx =>
          val chunkPx = math.min(SkiaSquiggleTiles.StripWidthPx, drawnPx - chunkStartPx).toFloat
          val _ = canvas.drawImageRect(
            strip,
            Rect.Companion.makeXYWH(0f, 0f, chunkPx, rows),
            Rect.Companion.makeXYWH((startXPx + chunkStartPx).toFloat, topPx.toFloat, chunkPx, rows),
            SkiaSquiggleTiles.Nearest,
            stripPaint,
            true
          )
        }
      )

  override def copyPixels(from: PixelRect, dyPx: Int): Unit =
    painted.forgetClear()
    pixelMover.copy(from, dyPx)

  def hideCursor(): Unit = ()

  def viewportWidth: Int                 = effectiveWidthPx / metrics.charWidth
  def viewportHeight: Int                = effectiveHeightPx / metrics.lineHeight
  override def devicePixelScaleX: Double = deviceScaleX
  override def devicePixelScaleY: Double = deviceScaleY

  def flush(): Unit =
    restoreTo(baseSaveCount)
    onFlush()

object SkiaRenderSurface:

  private val OpaqueAlpha = 255
  private val OpaqueBlack = 0xff000000

  /** A surface over the canvas of a window's render callback (a `SkiaLayer`'s `onRender`, or any `Canvas`). The canvas
    * is in device pixels, scaled here by the device scale, so the width and height are the layer's logical size.
    * Nothing is retained between frames, so the renderer draws everything and a pixel copy is not offered.
    */
  def onCanvas(
    canvas: Canvas,
    metrics: CellMetrics,
    font: FontSpec,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    deviceScale: Double,
    caches: SkiaTextCaches,
    styledFonts: StyledFontCache,
    onFlush: () => Unit = () => (),
    screen: Option[ScreenIdentity] = None
  ): SkiaRenderSurface =
    new SkiaRenderSurface(
      canvas,
      metrics,
      font,
      onFlush,
      logicalWidthPx,
      logicalHeightPx,
      deviceScale,
      deviceScale,
      screenIdentityOverride = screen,
      caches = caches,
      styledFonts = styledFonts
    )

  /** A surface over a raster `Surface` the caller keeps between frames, as a retained image is: the last flushed
    * frame's pixels are still there, so a renderer may skip unchanged rows and copy scrolled ones. Hand out the same
    * `Surface` for frames that should share pixels, and another (or [[onCanvas]]) for those that should not. A frame
    * whose `Surface` is closed once it is shown passes `keepsContent = false`: it holds no pixels for a later frame, so
    * it offers no [[persistentContentKey]] for the frame state to be kept under (#2881). Frames painted on several
    * surfaces that are kept equal pass the same `contentOwner`, which names the pixels instead of the `Surface`.
    */
  def retaining(
    surface: Surface,
    metrics: CellMetrics,
    font: FontSpec,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    deviceScale: Double,
    caches: SkiaTextCaches,
    styledFonts: StyledFontCache,
    onFlush: () => Unit = () => (),
    screen: Option[ScreenIdentity] = None,
    changes: Option[ChangeRecorder] = None,
    keepsContent: Boolean = true,
    contentOwner: Option[AnyRef] = None
  ): SkiaRenderSurface =
    new SkiaRenderSurface(
      surface.getCanvas,
      metrics,
      font,
      onFlush,
      logicalWidthPx,
      logicalHeightPx,
      deviceScale,
      deviceScale,
      retainedSurface = Some(surface),
      screenIdentityOverride = screen,
      caches = caches,
      styledFonts = styledFonts,
      changes = changes,
      keepsContent = keepsContent,
      contentOwner = contentOwner
    )

  /** The device size of a surface holding `logicalPx` at `deviceScale`, as the frame image is sized. */
  def deviceDimension(logicalPx: Int, deviceScale: Double): Int =
    SurfaceSizing.deviceImageDimension(logicalPx, deviceScale)
