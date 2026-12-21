package com.serenity.ui.skia

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.{AtomicReference, AtomicReferenceArray}

import scala.annotation.tailrec

import com.serenity.ui.renderer.{PanelOutlineDrawing, VerticalInk}
import org.jetbrains.skia.{Font, Rect}

/** Where the ink of glyphs lies above (negative) and below their baseline, from Skia's bounds of each glyph's outline.
  * Text is drawn unhinted ([[SkiaFontCache]]), so a glyph is drawn where it is measured; synthetic bold, which the
  * bounds may leave out, grows an outline by at most a twenty-fourth of the size.
  */
private[skia] object GlyphInk:

  def of(font: Font, glyphs: Array[Short]): VerticalInk =
    if glyphs.isEmpty then VerticalInk.Blank
    else
      val bold = if font.isEmboldened then font.getSize / 24.0 else 0.0
      font.getBounds(glyphs).foldLeft(VerticalInk.Blank) { (ink, box) =>
        if isBlank(box) then ink else ink.including(box.getTop - bold, box.getBottom + bold)
      }

  private def isBlank(box: Rect): Boolean = box.getRight <= box.getLeft || box.getBottom <= box.getTop

/** The ink of each character `font` draws on its own, as `drawString` maps characters to glyphs, measured once. */
final private[skia] class CharacterInk(font: Font):

  private val AsciiEnd = 128
  private val ascii    = new AtomicReferenceArray[VerticalInk](AsciiEnd)
  private val others   = new ConcurrentHashMap[Int, VerticalInk]()

  def of(text: String, from: Int, until: Int): VerticalInk =
    @tailrec
    def walk(index: Int, ink: VerticalInk): VerticalInk =
      if index >= until.min(text.length) then ink
      else
        val codePoint = text.codePointAt(index)
        walk(index + Character.charCount(codePoint), ink ++ inkOf(codePoint))
    walk(from.max(0), VerticalInk.Blank)

  private def inkOf(codePoint: Int): VerticalInk =
    if codePoint < AsciiEnd then
      Option(ascii.get(codePoint)).getOrElse {
        val ink = measured(codePoint)
        ascii.set(codePoint, ink)
        ink
      }
    else others.computeIfAbsent(codePoint, measured)

  private def measured(codePoint: Int): VerticalInk = GlyphInk.of(font, font.getUTF32Glyphs(Array(codePoint)))

/** Tells [[PanelOutlineDrawing.inkOf]] how far a surface's draws reach up and down (#2662). Every fill, rule and
  * outline reports its box with the stroke it is grown by, and every glyph draw its glyphs' ink on its baseline.
  */
private[skia] trait SkiaInkReach extends PanelOutlineDrawing:

  /** Where the canvas has been moved to from the frame's own pixels. */
  protected def translationPx: (Double, Double)

  private val probe = AtomicReference(Option.empty[VerticalInk])

  override def inkOf(render: => Unit): VerticalInk =
    val outer = probe.getAndSet(Some(VerticalInk.Blank))
    try
      render
      probe.get.getOrElse(VerticalInk.Unknown)
    finally
      val inner = probe.get.getOrElse(VerticalInk.Unknown)
      probe.set(outer.map(_ ++ inner))

  /** Whether a probe is listening, so a draw measures its glyphs only then. */
  protected def probing: Boolean = probe.get.isDefined

  /** A draw whose ink lies between `topPx` and `bottomPx` of the canvas. */
  protected def inked(topPx: Double, bottomPx: Double): Unit =
    if probing then
      val shiftY = translationPx._2
      probe.getAndUpdate(_.map(_.including(topPx + shiftY, bottomPx + shiftY))): Unit

  /** Glyphs drawn on `baseline` whose ink lies as `glyphs` says, relative to it. */
  protected def inkedGlyphs(glyphs: => VerticalInk, baseline: Float): Unit =
    if probing then
      glyphs match
        case VerticalInk.Blank                 => ()
        case VerticalInk.Spanning(top, bottom) => inked(baseline + top, baseline + bottom)
        case VerticalInk.Unknown               => probe.getAndUpdate(_.map(_ ++ VerticalInk.Unknown)): Unit
