package com.serenity.ui.skia

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference, AtomicReferenceArray, DoubleAccumulator}

import scala.annotation.tailrec

import com.serenity.ui.renderer.{PanelOutlineDrawing, VerticalInk}
import org.jetbrains.skia.Font

/** The ink top and bottom (from the baseline, top negative) of each glyph or character of one font, measured the first
  * time it is asked for and kept in pages of 256, so a font's table holds only the pages its text uses. Text is drawn
  * unhinted ([[SkiaFontCache]]), so a glyph is drawn where Skia measures its outline; synthetic bold, which the bounds
  * may leave out, grows an outline by at most a twenty-fourth of the size.
  */
final private[skia] class InkTable private (measure: Int => Option[(Float, Float)]):

  private val PageBits = 8
  private val PageSize = 1 << PageBits
  private val NoPage   = Array.emptyFloatArray
  private val pages =
    new AtomicReferenceArray[Array[Float]](Array.fill((Character.MAX_CODE_POINT >> PageBits) + 1)(NoPage))

  /** Adds the ink of `id` to `tally`; an id with no ink adds nothing. */
  def addTo(tally: GlyphTally, id: Int): Unit =
    val page  = pageOf(id)
    val index = 2 * (id & (PageSize - 1))
    if java.lang.Float.isNaN(page(index)) then
      val (top, bottom) = measure(id).getOrElse((Float.PositiveInfinity, Float.NegativeInfinity))
      page(index + 1) = bottom
      page(index) = top
    tally.glyph(page(index), page(index + 1))

  /** Adds the ink of each code point of `text[from, until)`, for a table of characters. */
  def addAll(tally: GlyphTally, text: String, from: Int, until: Int): Unit =
    @tailrec
    def walk(index: Int): Unit =
      if index < until.min(text.length) then
        val codePoint = text.codePointAt(index)
        addTo(tally, codePoint)
        walk(index + Character.charCount(codePoint))
    walk(from.max(0))

  private def pageOf(id: Int): Array[Float] =
    val number = (id >>> PageBits).min(pages.length - 1)
    val page   = pages.get(number)
    if page.nonEmpty then page
    else
      val fresh = Array.fill(2 * PageSize)(Float.NaN)
      if pages.compareAndSet(number, NoPage, fresh) then fresh else pages.get(number)

private[skia] object InkTable:

  /** Glyph ids of `font`. */
  def glyphs(font: Font): InkTable =
    val bold = if font.isEmboldened then font.getSize / 24f else 0f
    InkTable { glyph =>
      font
        .getBounds(Array(glyph.toShort))
        .headOption
        .filter(box => box.getRight > box.getLeft && box.getBottom > box.getTop)
        .map(box => (box.getTop - bold, box.getBottom + bold))
    }

  /** Code points `font` draws on its own, as `drawString` maps them to glyphs. */
  def characters(font: Font, glyphs: InkTable): InkTable =
    InkTable { codePoint =>
      font.getUTF32Glyphs(Array(codePoint)).headOption.flatMap { glyph =>
        val tally = GlyphTally.standalone()
        glyphs.addTo(tally, glyph.toInt & 0xffff)
        tally.span
      }
    }

/** Where the glyphs of one draw put ink: each glyph's top and bottom, from a baseline `offsetPx` down the frame. */
final private[skia] class GlyphTally private (tally: InkTally, offsetPx: Double):

  def glyph(topPx: Float, bottomPx: Float): Unit =
    if topPx <= bottomPx then tally.add(offsetPx + topPx, offsetPx + bottomPx)

  /** Glyphs whose ink cannot be placed. */
  def unknown(): Unit = tally.unknown()

  private[skia] def span: Option[(Float, Float)] = tally.ink match
    case VerticalInk.Spanning(top, bottom) => Some((top.toFloat, bottom.toFloat))
    case _                                 => None

private[skia] object GlyphTally:
  def apply(tally: InkTally, offsetPx: Double): GlyphTally = new GlyphTally(tally, offsetPx)
  def standalone(): GlyphTally                             = new GlyphTally(InkTally(), 0.0)

/** The ink of everything drawn while one probe listens, gathered without allocating per draw. */
final private[skia] class InkTally:
  private val top      = new DoubleAccumulator((a, b) => math.min(a, b), Double.PositiveInfinity)
  private val bottom   = new DoubleAccumulator((a, b) => math.max(a, b), Double.NegativeInfinity)
  private val unplaced = new AtomicBoolean(false)

  def add(topPx: Double, bottomPx: Double): Unit =
    top.accumulate(topPx)
    bottom.accumulate(bottomPx)

  def unknown(): Unit = unplaced.set(true)

  def ink: VerticalInk =
    if unplaced.get then VerticalInk.Unknown
    else if top.get > bottom.get then VerticalInk.Blank
    else VerticalInk.Spanning(top.get, bottom.get)

/** Tells [[PanelOutlineDrawing.inkOf]] how far a surface's draws reach up and down (#2662). Every fill, rule and
  * outline reports its box with the stroke it is grown by, and every glyph draw its glyphs' ink on its baseline.
  */
private[skia] trait SkiaInkReach extends PanelOutlineDrawing:

  /** Where the canvas has been moved to from the frame's own pixels. */
  protected def translationXPx: Double
  protected def translationYPx: Double

  private val probe = AtomicReference(Option.empty[InkTally])

  override def inkOf(render: => Unit): VerticalInk =
    val tally = InkTally()
    val outer = probe.getAndSet(Some(tally))
    try
      render
      tally.ink
    finally
      probe.set(outer)
      outer.foreach(enclosing =>
        tally.ink match
          case VerticalInk.Blank                 => ()
          case VerticalInk.Spanning(top, bottom) => enclosing.add(top, bottom)
          case VerticalInk.Unknown               => enclosing.unknown()
      )

  /** A draw whose ink lies between `topPx` and `bottomPx` of the canvas. */
  protected def inked(topPx: Double, bottomPx: Double): Unit =
    // Matched rather than `foreach`ed: every fill of every frame comes here, and a closure would be allocated for each.
    probe.get match
      case Some(tally) =>
        val shiftY = translationYPx
        tally.add(topPx + shiftY, bottomPx + shiftY)
      case None => ()

  /** What glyphs drawn on `baseline` of the canvas tell, while a probe listens. */
  protected def glyphsOn(baseline: Float): Option[GlyphTally] =
    probe.get.map(GlyphTally(_, baseline + translationYPx))
