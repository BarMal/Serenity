package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap}

import com.serenity.ui.layout.GlyphAdvances
import com.serenity.ui.layout.TextMeasurer.FontRun
import com.serenity.ui.renderer.BackendCacheKey
import org.jetbrains.skia.Font

/** What the shaping of a text in a font comes to, kept for every owner of one set of shared slots. It is the same
  * wherever it is asked for, so a window's surfaces, its state and its next window shape a text once between them, as
  * they resolve a typeface once ([[SharedTypefaces]]). Everything held is JVM arrays, bounded by the measurer that
  * fills it, and the advances of a paragraph go when nothing holds them.
  */
final private[skia] class ShapingMemos:
  val shapings    = new ConcurrentHashMap[ShapingMemos.ShapedKey, ShapedGlyphs]()
  val shapedChars = new AtomicLong(0L)
  val drawn       = new ConcurrentHashMap[ShapingMemos.ShapedKey, (Array[Float], Float)]()
  val drawnChars  = new AtomicLong(0L)
  val pairs       = new ConcurrentHashMap[ShapingMemos.PairKey, java.lang.Float]()
  val cuts        = new ConcurrentHashMap[ShapingMemos.CutKey, java.lang.Boolean]()
  val spaceCuts   = new ConcurrentHashMap[ShapingMemos.SpaceCutKey, java.lang.Boolean]()
  val substitutes = new ConcurrentHashMap[ShapingMemos.FontKey, java.lang.Boolean]()
  val asciiTables = new ConcurrentHashMap[ShapingMemos.FontKey, AsciiAdvanceTable]()
  val asciiChars  = new ConcurrentHashMap[ShapingMemos.FontKey, AtomicLong]()
  val asciiReads  = new ConcurrentHashMap[ShapingMemos.FontKey, CompletableFuture[AsciiAdvanceTable]]()
  val certified   = new ConcurrentHashMap[ShapingMemos.FaceKey, AsciiCertification]()
  val certifying  = new ConcurrentHashMap[ShapingMemos.FaceKey, CompletableFuture[AsciiCertification]]()
  val advances    = new WeakMemo[ShapingMemos.AdvancesKey, GlyphAdvances]()

  def rememberDrawn(key: ShapingMemos.ShapedKey, origins: (Array[Float], Float), maxEntries: Int): Unit =
    if drawn.size >= maxEntries || drawnChars.get + key.text.length > ShapingMemos.MaxDrawnChars then
      drawn.clear()
      drawnChars.set(0L)
    if Option(drawn.put(key, origins)).isEmpty then drawnChars.addAndGet(key.text.length.toLong): Unit

private[skia] object ShapingMemos:

  val Key = BackendCacheKey(classOf[ShapingMemos])

  /** Characters of text whose drawn origins are kept before the memo starts again (about 6 MiB, #1798). */
  val MaxDrawnChars = 1_048_576L

  /** What a shaping reads of a font, by value: Skiko compares two fonts by value but hashes them by address, so a font
    * made by another owner for the same face would never be found. Ligatures are the font's spec, which the font does
    * not say.
    */
  final case class FontKey(
      typeface: Int,
      size: Float,
      skewX: Float,
      scaleX: Float,
      emboldened: Boolean,
      ligatures: Boolean
  )

  object FontKey:
    def of(font: Font, ligatures: Boolean): FontKey =
      FontKey(font.getTypeface.getUniqueId, font.getSize, font.getSkewX, font.getScaleX, font.isEmboldened, ligatures)

  /** What a face's layout tables say of its ASCII depends on the face and the features its spec turns on, not the size.
    */
  final case class FaceKey(typeface: Int, ligatures: Boolean)

  final case class ShapedKey(text: String, font: FontKey, level: Byte)

  final case class PairKey(font: FontKey, first: Char, second: Char)

  final case class CutKey(text: String, cut: Int, font: FontKey)

  final case class SpaceCutKey(font: FontKey, next: Char)

  final case class AdvancesKey(text: String, runs: Vector[FontRun])
