package com.serenity.ui.renderer

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.PixelRect

/** What a [[com.serenity.ui.skia.SkiaRenderSurface]] knows about the pixels it has painted since it last cleared the
  * viewport, so a run can leave out a background fill that would repeat the clear.
  *
  * Everything is in the logical pixels the clears and runs are expressed in. Anything painted under a translation is
  * moved back to those before it is compared, and anything the tracking cannot place -- a pixel copy, a layer composite
  * -- forgets the clear altogether, which only ever costs a redundant fill, never a missing one.
  *
  * What was painted is kept pixel by pixel ([[TouchedPixels]]), because leaving a fill out is not only cheaper: the
  * fill would wipe the ink the row above hangs into this one. Whether it is left out may depend only on what was
  * painted there, never on what was painted elsewhere, or a frame that redraws one row and a frame that draws them all
  * differ (#2634).
  *
  * Every draw reports here and every run asks here, many times a frame, so the calls take plain ints and allocate
  * nothing. A surface is painted by one thread at a time, which is what lets the edges of the last run be a contained
  * scratch array.
  */
final private[ui] class PaintedPixels(spare: TouchedPixels.Spare):
  import PaintedPixels.*

  private val clean       = AtomicReference[Option[CleanBackground]](None)
  private val translation = AtomicReference(Translation.Zero)
  private val translucent = AtomicBoolean(false)
  private val lastRun     = new Array[Int](4)
  private val touchedArea = TouchedPixels(spare)
  private val within      = AtomicReference(Everywhere)

  def setTranslucent(isTranslucent: Boolean): Unit = translucent.set(isTranslucent)

  def withTranslation(xPx: Double, yPx: Double)(render: => Unit): Unit =
    val outer = translation.get()
    translation.set(Translation(outer.xPx + xPx, outer.yPx + yPx))
    try render
    finally translation.set(outer)

  /** The viewport was cleared to `color` everywhere in `cleared`. A clear that was itself moved, clipped or blended is
    * not a clean slate.
    */
  def cleared(color: RenderColor, cleared: scala.collection.immutable.List[PixelRect], clipped: Boolean): Unit =
    val everythingCleared = translation.get().isZero && !translucent.get() && !clipped
    clean.set(if everythingCleared then CleanBackground.cleared(color, cleared) else None)
    reset(lastRun)
    touchedArea.reset(cleared)

  /** `strip` was cleared to `color`, and `render` paints into it alone: there it finds what a frame that has just
    * cleared everything does. What `render` paints is clipped to the strip, so only the strip's share of a run counts.
    */
  def repainting(color: RenderColor, strip: PixelRect)(render: => Unit): Unit =
    CleanBackground.cleared(color, List(strip)).filter(_ => translation.get().isZero && !translucent.get()) match
      case None =>
        touched(strip.xPx, strip.yPx, strip.widthPx, strip.heightPx)
        render
      case fresh =>
        val before = clean.getAndSet(fresh)
        val outer  = within.getAndSet(strip)
        reset(lastRun)
        touchedArea.forget(strip)
        try render
        finally
          within.set(outer)
          clean.set(before)
          touched(strip.xPx, strip.yPx, strip.widthPx, strip.heightPx)

  /** Something other than a run painted `xPx, yPx, widthPx, heightPx` (in the current translation). */
  def touched(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int): Unit =
    val moved = translation.get()
    touchedArea.add(moved.left(xPx), moved.top(yPx), moved.right(xPx + widthPx), moved.bottom(yPx + heightPx))

  def forgetClear(): Unit = clean.set(None)

  /** The frame is finished. */
  def release(): Unit =
    forgetClear()
    touchedArea.release()

  /** Fills what a run over `left, top, right, bottom` (in the current translation) needs of its `background` before its
    * glyphs, and says whether it needed any. Pixels still holding the cleared colour need none: no other draw, nor the
    * run painted just before (whose edge pixels a fractional position can share), has reached them, and nothing
    * translucent is in force to make a second fill differ from the first. Of the others only the pixel rows are filled
    * that hold one, across the run, so ink hanging into the run from beside it is wiped where something was painted and
    * nowhere else.
    */
  def fillUnclean(left: Int, top: Int, right: Int, bottom: Int, background: RenderColor)(fill: Fill): Boolean =
    val moved = translation.get()
    val strip = within.get()
    val l     = moved.left(left).max(strip.xPx)
    val t     = moved.top(top).max(strip.yPx)
    val r     = moved.right(right).min(strip.rightPx)
    val b     = moved.bottom(bottom).min(strip.bottomPx)
    val cleanSlate = !translucent.get() && !overlaps(lastRun, l, t, r, b) &&
      (clean.get() match
        case Some(cleared) => cleared.covers(l, t, r, b, background)
        case None          => false)
    val first = if cleanSlate then touchedArea.firstRow(l, t, r, b) else t
    if first >= b then false
    else
      if cleanSlate && moved.isZero then fill(left, first, right, touchedArea.lastRow(l, t, r, b) + 1)
      else fill(left, top, right, bottom)
      true

  def ranOver(left: Int, top: Int, right: Int, bottom: Int): Unit =
    val moved = translation.get()
    store(lastRun, moved.left(left), moved.top(top), moved.right(right), moved.bottom(bottom))

  private def reset(edges: Array[Int]): Unit = store(edges, 0, 0, 0, 0)

  private def store(edges: Array[Int], left: Int, top: Int, right: Int, bottom: Int): Unit =
    edges(0) = left
    edges(1) = top
    edges(2) = right
    edges(3) = bottom

  private def overlaps(edges: Array[Int], left: Int, top: Int, right: Int, bottom: Int): Boolean =
    edges(0) < right && left < edges(2) && edges(1) < bottom && top < edges(3)

object PaintedPixels:

  /** Wider than any frame, yet with edges that still fit an Int. */
  private val Everywhere = PixelRect(-(1 << 29), -(1 << 29), 1 << 30, 1 << 30)

  /** Paints a run's background over `left, top, right, bottom`. */
  trait Fill:
    def apply(left: Int, top: Int, right: Int, bottom: Int): Unit

  /** How far the graphics has been moved from the origin the clears and runs are expressed against. */
  final private case class Translation(xPx: Double, yPx: Double):
    def isZero: Boolean = xPx == 0.0 && yPx == 0.0

    def left(edge: Int): Int   = if isZero then edge else math.floor(edge + xPx).toInt
    def top(edge: Int): Int    = if isZero then edge else math.floor(edge + yPx).toInt
    def right(edge: Int): Int  = if isZero then edge else math.ceil(edge + xPx).toInt
    def bottom(edge: Int): Int = if isZero then edge else math.ceil(edge + yPx).toInt

  private object Translation:
    val Zero: Translation = Translation(0.0, 0.0)
