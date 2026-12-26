package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.{PanelOutlineDrawing, PreservedPixels, SurfaceActivity}
import org.jetbrains.skia.{Canvas, Rect}

/** Keeps drawing off the pixels a frame holds correct, so a redrawn row's antialiased ink cannot land on a kept row's
  * (#2481). A clip on the canvas for the whole painting would send every antialiased edge it draws through Skia's
  * clip-mask path, which rounds its coverage differently from the unclipped one, so only the draws that can reach a
  * kept rect are clipped.
  */
private[skia] trait SkiaExcludedPixels extends PanelOutlineDrawing:

  protected def canvas: Canvas

  def activity: SurfaceActivity

  /** Where the canvas has been moved to from the pixels the kept rects are in. */
  protected def translationPx: (Double, Double)

  /** The width and height of the canvas, which is all the pixels there are to paint. */
  protected def extentPx: (Int, Int)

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
    val (shiftX, _) = translationPx
    keptOff(Some((math.floor(left + shiftX).toInt, math.ceil(right + shiftX).toInt)), top, bottom)(draw)

  /** As [[awayFromKept]] for text drawn as one string from its run's left: the reach runs the width of the canvas, as
    * the string can come out wider than the advances its layout measured, and an edge of its own a line past its box
    * would cut its glyphs off on the row it owns. Only a kept rect bounds where it draws.
    */
  private[skia] def awayFromKeptAcross(top: Float, bottom: Float)(draw: => Unit): Unit =
    keptOff(None, top, bottom)(draw)

  /** `across` is the draw's box from left to right on the frame's pixels; none for one whose reach is the canvas. */
  private def keptOff(across: Option[(Int, Int)], top: Float, bottom: Float)(draw: => Unit): Unit =
    val kept = keptReach.get
    if kept.rects.isEmpty then draw
    else
      val (shiftX, shiftY) = translationPx
      val (width, height)  = extentPx
      val visible          = PixelRect(math.floor(shiftX).toInt, math.floor(shiftY).toInt, width + 1, height + 1)
      val boxTop           = math.floor(top + shiftY).toInt
      val boxBottom        = math.ceil(bottom + shiftY).toInt
      val margin           = (boxBottom - boxTop).max(4)
      val (boxLeft, boxRight, sideMargin) =
        across.fold((visible.xPx, visible.rightPx, 0))((left, right) => (left, right, margin))
      val near = PreservedPixels.near(kept.rects, boxLeft, boxTop, boxRight, boxBottom, margin)
      if near.isEmpty then draw
      else
        val reach = PixelRect(
          boxLeft - sideMargin,
          boxTop - margin,
          boxRight - boxLeft + 2 * sideMargin,
          boxBottom - boxTop + 2 * margin
        )
        val pieces = kept.uncoveredWithin(reach, visible, () => activity.clipSwept())
        activity.clipDrawn(pieces.size)
        pieces.foreach { piece =>
          val saved = canvas.save()
          try
            val _ = canvas.clipRect(
              Rect.Companion.makeLTRB(
                (piece.xPx - shiftX).toFloat,
                (piece.yPx - shiftY).toFloat,
                (piece.xPx + piece.widthPx - shiftX).toFloat,
                (piece.yPx + piece.heightPx - shiftY).toFloat
              ),
              false
            )
            draw
          finally
            val _ = canvas.restoreToCount(saved)
        }
