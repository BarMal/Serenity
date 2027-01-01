package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.{PaintedPixels, PanelOutlineDrawing, PreservedPixels, SurfaceActivity}
import org.jetbrains.skia.{Canvas, ClipMode, Rect}

/** Keeps drawing off the pixels a frame holds correct, so a redrawn row's antialiased ink cannot land on a kept row's
  * (#2481). A clip on the canvas for the whole painting would send every antialiased edge it draws through Skia's
  * clip-mask path, which rounds its coverage differently from the unclipped one, so only the draws that can reach a
  * kept rect are clipped, and a shape by rectangles rather than by a clip with holes. Text needs only the one clip.
  */
private[skia] trait SkiaExcludedPixels extends PanelOutlineDrawing:

  protected def canvas: Canvas

  def activity: SurfaceActivity

  /** Where the canvas has been moved to from the pixels the kept rects are in. */
  protected def translationXPx: Double
  protected def translationYPx: Double

  def devicePixelScaleX: Double

  def devicePixelScaleY: Double

  /** The width and height of the canvas, which is all the pixels there are to paint. */
  protected def extentPx: (Int, Int)

  protected def painted: PaintedPixels

  def fillPixelRect(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int, color: RenderColor): Unit

  override def withClearedPixels(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int, color: RenderColor)(
    render: => Unit
  ): Unit =
    withPixelClip(xPx, yPx, widthPx, heightPx) {
      fillPixelRect(xPx, yPx, widthPx, heightPx, color)
      painted.repainting(color, PixelRect(xPx, yPx, widthPx, heightPx))(render)
    }

  private val keptReach = AtomicReference(KeptReach(Nil))

  override def keepsOffPixels: Boolean = true

  override def withoutPixels(kept: List[PixelRect])(render: => Unit): Unit =
    val before = keptReach.getAndSet(KeptReach(kept))
    try render
    finally keptReach.set(before)

  /** Runs `draw`, whose ink stays within a line's height of the box `left, top, right, bottom` (in the canvas's own
    * coordinates, as [[SkiaRenderSurface]] records a run's reach), off the kept rects that ink can reach: once for each
    * rectangle of that reach the kept rects leave. A rectangle clip leaves an antialiased edge's coverage as the
    * unclipped draw has it, which a clip that cuts a rect out does not. A draw out of reach of all of them is not
    * clipped at all.
    */
  private[skia] def awayFromKept(left: Float, top: Float, right: Float, bottom: Float)(draw: => Unit): Unit =
    val box = onFrame(left, top, right, bottom)
    inEachPieceOf(box, inkMargin(box))(draw)

  /** As [[awayFromKept]] for a draw that paints whole pixels inside `box` and none outside it, so it is clipped only
    * when the box itself overlaps a kept rect. At a scale whose device pixels are not the box's, an edge the two share
    * can round into the other, which a pixel's margin allows for.
    */
  private[skia] def awayFromKeptInside(box: PixelRect)(draw: => Unit): Unit =
    val margin = if devicePixelScaleX.isWhole && devicePixelScaleY.isWhole then 0 else 1
    inEachPieceOf(onFrame(box.xPx.toFloat, box.yPx.toFloat, box.rightPx.toFloat, box.bottomPx.toFloat), margin)(draw)

  /** As [[awayFromKept]] for a run of text, which is drawn once, under one clip with the kept rects cut out of it. Skia
    * draws glyphs from finished masks, which a clip of whole pixels cuts without changing what is left, so the
    * antialiasing that keeps shapes from sharing such a clip does not come into it. A glyph over 256 device pixels is
    * an outline, whose edge does change a little, but less than when it is drawn in pieces.
    *
    * Its reach runs the width of the canvas, as the string can come out wider than the advances its layout measured,
    * and an edge of its own a line past its box would cut its glyphs off on the row it owns.
    */
  private[skia] def textAwayFromKept(top: Float, bottom: Float)(draw: => Unit): Unit =
    val (width, _) = extentPx
    val box        = onFrame(0f, top, width.toFloat, bottom)
    val near       = keptNear(box, inkMargin(box))
    if near.isEmpty then draw
    else
      activity.clipDrawn(1)
      clipped(near, ClipMode.DIFFERENCE)(draw)

  /** How far from its box a draw's ink may land. */
  private def inkMargin(box: PixelRect): Int = box.heightPx.max(4)

  private def keptNear(box: PixelRect, margin: Int): List[PixelRect] =
    PreservedPixels.near(keptReach.get.rects, box.xPx, box.yPx, box.rightPx, box.bottomPx, margin)

  private def inEachPieceOf(box: PixelRect, margin: Int)(draw: => Unit): Unit =
    if keptNear(box, margin).isEmpty then draw
    else
      val shiftX          = translationXPx
      val shiftY          = translationYPx
      val (width, height) = extentPx
      val visible         = PixelRect(math.floor(shiftX).toInt, math.floor(shiftY).toInt, width + 1, height + 1)
      val reach =
        PixelRect(box.xPx - margin, box.yPx - margin, box.widthPx + 2 * margin, box.heightPx + 2 * margin)
      val pieces = keptReach.get.uncoveredWithin(
        reach,
        visible,
        () =>
          println(
            s"PROBE sweep box=$box margin=$margin reach=$reach from ${Thread.currentThread.getStackTrace.drop(5).filter(e => e.getClassName.contains("serenity")).take(22).map(_.getMethodName).mkString(" < ")}"
          )
          activity.clipSwept()
      )
      activity.clipDrawn(pieces.size)
      pieces.foreach(piece => clipped(List(piece), ClipMode.INTERSECT)(draw))

  private def clipped(rects: List[PixelRect], mode: ClipMode)(draw: => Unit): Unit =
    val saved = canvas.save()
    try
      rects.foreach { rect =>
        val _ = canvas.clipRect(onCanvas(rect), mode, false)
      }
      draw
    finally
      val _ = canvas.restoreToCount(saved)

  /** The whole pixels of the frame that a box in the canvas's own coordinates touches. */
  private def onFrame(left: Float, top: Float, right: Float, bottom: Float): PixelRect =
    val shiftX = translationXPx
    val shiftY = translationYPx
    val (x, y) = (math.floor(left + shiftX).toInt, math.floor(top + shiftY).toInt)
    PixelRect(x, y, math.ceil(right + shiftX).toInt - x, math.ceil(bottom + shiftY).toInt - y)

  private def onCanvas(rect: PixelRect): Rect =
    val shiftX = translationXPx
    val shiftY = translationYPx
    Rect.Companion.makeLTRB(
      (rect.xPx - shiftX).toFloat,
      (rect.yPx - shiftY).toFloat,
      (rect.rightPx - shiftX).toFloat,
      (rect.bottomPx - shiftY).toFloat
    )
