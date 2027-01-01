package com.serenity.ui.skia

import java.lang.invoke.{MethodHandle, MethodHandles, MethodType}
import java.util.concurrent.ConcurrentHashMap

import scala.jdk.CollectionConverters.*
import scala.util.Try

import cats.syntax.all.*
import com.serenity.ui.renderer.{FontSpec, ShapeTraffic}
import org.jetbrains.skia.shaper.{BidiRun, FontRun, LanguageRun, ScriptRun, Shaper}
import org.jetbrains.skia.{Canvas, Font, Paint, TextBlob, TextBlobBuilder, TextLine}

/** Text shaped once in one Skia font, from which any range of it can be drawn without shaping it again. The Skia
  * stretch of shaped text: a range keeps the glyphs of its characters where whole-text shaping put them, so a range
  * drawn at its own left edge continues the glyphs beside it, and a ligature belongs to the range holding its first
  * character.
  */
trait SkiaShapedStretch:

  /** The shaped x of the glyph that starts at this character, `None` when no glyph does (inside a ligature). */
  def leftEdgeOf(charIndex: Int): Option[Float]

  /** Draws the glyphs of `[from, until)` with the first of them at `x`. */
  def draw(canvas: Canvas, from: Int, until: Int, x: Float, baseline: Float, paint: Paint): Unit

  /** Frees the native glyphs of a stretch nothing will draw again, rather than leaving them to the heap's collector. */
  private[skia] def release(): Unit

  /** Adds the ink of the glyphs `[from, until)` draws to `onto`, each measured in its font's table from `inkOf`; text
    * whose glyphs are not known adds ink that cannot be placed.
    */
  def addInk(from: Int, until: Int, inkOf: Font => InkTable, onto: GlyphTally): Unit

/** Latin-script text, shaped by HarfBuzz with caller-supplied runs: the glyphs and their positions stay on the JVM, so
  * a range is a blob built from a slice of them. `TextLine.make` and `Shaper.shape(text, font)` build ICU and font
  * fallback iterators on every call, about 3.7 ms each however short the text (#1812 spike), which these runs skip.
  */
final private class GlyphStretch(
    font: Font,
    textLength: Int,
    glyphs: Array[Short],
    xs: Array[Float],
    clusters: Array[Int],
    fontOfChar: Int => Font
) extends SkiaShapedStretch:

  private val MaxRanges = 64
  private val whole     = blobOf(allGlyphs)
  private val ranges    = new ConcurrentHashMap[Long, Option[TextBlob]]()

  def leftEdgeOf(charIndex: Int): Option[Float] =
    clusters.indexOf(charIndex) match
      case -1    => None
      case glyph => Some(xs(glyph))

  def draw(canvas: Canvas, from: Int, until: Int, x: Float, baseline: Float, paint: Paint): Unit =
    if from <= 0 && until >= textLength then whole.foreach(canvas.drawTextBlob(_, x, baseline, paint))
    else
      if ranges.size >= MaxRanges then ranges.clear()
      ranges
        .computeIfAbsent(rangeKey(from, until), _ => rangeOf(from, until))
        .foreach(canvas.drawTextBlob(_, x, baseline, paint))

  /** Kept per range as its blob is: a stretch is a whole paragraph and a row draws a few ranges of it, so measuring a
    * range afresh would walk every glyph of the paragraph for each.
    */
  def addInk(from: Int, until: Int, inkOf: Font => InkTable, onto: GlyphTally): Unit =
    if inkRanges.size >= MaxRanges then inkRanges.clear()
    val span = inkRanges.computeIfAbsent(rangeKey(from, until), _ => inkSpanOf(from, until, inkOf))
    onto.glyph(span(0), span(1))

  private val inkRanges = new ConcurrentHashMap[Long, Array[Float]]()

  private def rangeKey(from: Int, until: Int): Long = (from.toLong << 32) | (until.toLong & 0xffffffffL)

  private def inkSpanOf(from: Int, until: Int, inkOf: Font => InkTable): Array[Float] =
    val tally = GlyphTally.standalone()
    @annotation.tailrec
    def walk(glyph: Int, tableFont: Font, table: InkTable): Unit =
      if glyph < glyphs.length then
        val char = clusters(glyph)
        if char >= from && char < until then
          val glyphFont = fontOfChar(char)
          val inks      = if glyphFont eq tableFont then table else inkOf(glyphFont)
          inks.addTo(tally, glyphs(glyph) & 0xffff)
          walk(glyph + 1, glyphFont, inks)
        else walk(glyph + 1, tableFont, table)
    walk(0, font, inkOf(font))
    tally.span.fold(Array(Float.PositiveInfinity, Float.NegativeInfinity))((top, bottom) => Array(top, bottom))

  private[skia] def release(): Unit =
    whole.foreach(_.close())
    ranges.values.forEach(_.foreach(_.close()))
    ranges.clear()

  private def allGlyphs: Array[Int] = Array.range(0, glyphs.length)

  private def rangeOf(from: Int, until: Int): Option[TextBlob] =
    val selected = allGlyphs.filter(glyph => clusters(glyph) >= from && clusters(glyph) < until)
    blobOf(selected, selected.foldLeft(Float.MaxValue)((left, glyph) => left.min(xs(glyph))))

  /** Glyph indices in an array: every new row of text makes a blob of all of its glyphs, and boxing each glyph,
    * position and index doubled the time that takes.
    */
  private def blobOf(selected: Array[Int], leftmost: Float = 0f): Option[TextBlob] =
    Option.when(selected.nonEmpty) {
      if selected.forall(glyph => fontOfChar(clusters(glyph)) eq font) then
        TextBlob.Companion.makeFromPosH(selected.map(glyphs(_)), selected.map(xs(_) - leftmost), 0f, font)
      else mixedBlob(selected, leftmost)
    }

  /** The glyphs of fallback fonts beside the base font's, one run of the blob for each stretch in one font. */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  private def mixedBlob(selected: Array[Int], leftmost: Float): TextBlob =
    val builder = new TextBlobBuilder()
    val groups = selected.foldLeft(Vector.empty[(Font, Vector[Int])]) { (groups, glyph) =>
      val glyphFont = fontOfChar(clusters(glyph))
      groups.lastOption match
        case Some((previous, members)) if previous eq glyphFont =>
          groups.dropRight(1) :+ ((previous, members :+ glyph))
        case _ => groups :+ ((glyphFont, Vector(glyph)))
    }
    groups.foreach { (groupFont, members) =>
      val _ = builder.appendRunPosH(
        groupFont,
        members.map(glyphs(_)).toArray,
        members.map(xs(_) - leftmost).toArray,
        0f,
        null
      )
    }
    builder.build()

/** Text no other route takes, laid out by Skia's own shaper with its bidi, script and font-fallback runs. A line cannot
  * be sliced, so a range is the line drawn so its range starts at `x` and clipped to the range.
  */
final private class LineStretch(line: TextLine, textLength: Int) extends SkiaShapedStretch:

  def leftEdgeOf(charIndex: Int): Option[Float] =
    Option.when(charIndex >= 0 && charIndex <= textLength)(line.getCoordAtOffset(charIndex))

  def draw(canvas: Canvas, from: Int, until: Int, x: Float, baseline: Float, paint: Paint): Unit =
    val start = line.getCoordAtOffset(from.max(0).min(textLength))
    val end   = line.getCoordAtOffset(until.max(0).min(textLength))
    RangeClip.around(canvas, x, baseline, line.getAscent.abs, end - start) {
      val _ = canvas.drawTextLine(line, x - start, baseline, paint)
    }

  /** Skia's own shaper chose the glyphs, which the line does not hand out. */
  def addInk(from: Int, until: Int, inkOf: Font => InkTable, onto: GlyphTally): Unit = onto.unknown()

  private[skia] def release(): Unit = line.close()

/** Text with tabs laid out as a line for each stretch between them, each tab `tabAdvance` wide: `lines` are each
  * stretch's start, end and line, `edges` every character's left edge and the text's end.
  */
final private class TabbedLineStretch private (lines: Vector[(Int, Int, TextLine)], edges: Array[Float])
    extends SkiaShapedStretch:

  def leftEdgeOf(charIndex: Int): Option[Float] =
    Option.when(charIndex >= 0 && charIndex < edges.length)(edges(charIndex))

  def draw(canvas: Canvas, from: Int, until: Int, x: Float, baseline: Float, paint: Paint): Unit =
    val origin = edges(from.max(0).min(edges.length - 1))
    lines.foreach { (start, end, line) =>
      val first = from.max(start)
      val last  = until.min(end)
      if first < last then
        val left  = line.getCoordAtOffset(first - start)
        val right = line.getCoordAtOffset(last - start)
        val drawX = x + edges(first) - origin
        RangeClip.around(canvas, drawX, baseline, line.getAscent.abs, right - left) {
          val _ = canvas.drawTextLine(line, drawX - left, baseline, paint)
        }
    }

  /** Skia's own shaper chose the glyphs, which the lines do not hand out. */
  def addInk(from: Int, until: Int, inkOf: Font => InkTable, onto: GlyphTally): Unit = onto.unknown()

  private[skia] def release(): Unit = lines.foreach((_, _, line) => line.close())

private object TabbedLineStretch:

  def apply(text: String, tabAdvance: Float, lineOf: String => TextLine): TabbedLineStretch =
    val edges = new Array[Float](text.length + 1)
    val lines = Vector.newBuilder[(Int, Int, TextLine)]
    @annotation.tailrec
    def lay(index: Int, x: Float): Unit =
      if index >= text.length then edges(text.length) = x
      else if text.charAt(index) == '\t' then
        edges(index) = x
        lay(index + 1, x + tabAdvance)
      else
        val end  = Some(text.indexOf('\t', index)).filter(_ >= 0).getOrElse(text.length)
        val line = lineOf(text.substring(index, end))
        (index until end).foreach(at => edges(at) = x + line.getCoordAtOffset(at - index))
        lines += ((index, end, line))
        lay(end, x + line.getCoordAtOffset(end - index))
    lay(0, 0f)
    new TabbedLineStretch(lines.result(), edges)

/** A range of a line that cannot be sliced is the whole line drawn so the range starts at `x`, clipped to the range. */
private[skia] object RangeClip:

  private val MarginPx = 4f

  def around(canvas: Canvas, x: Float, baseline: Float, ascent: Float, width: Float)(draw: => Unit): Unit =
    val saved = canvas.save()
    try
      val _ = canvas.clipRect(x, baseline - ascent - MarginPx, x + width, baseline + MarginPx * 8, false)
      draw
    finally
      val _ = canvas.restoreToCount(saved)

/** Text shaped in our own font runs, one glyph to each character, drawn the way [[LineStretch]] draws a line: the whole
  * line placed so the range starts at `x`, clipped to the range. The glyphs, positions and fonts are the ones
  * `TextLine` gives for the same text, which `FallbackRunsSpec` checks for every code point it is used for.
  */
final private class RunsStretch(
    blob: Option[TextBlob],
    xs: Array[Float],
    width: Float,
    ascent: Float,
    glyphsByFont: List[(Font, Int, Array[Short])]
) extends SkiaShapedStretch:

  /** One glyph to each character, so a character's index is its glyph's. */
  def addInk(from: Int, until: Int, inkOf: Font => InkTable, onto: GlyphTally): Unit =
    glyphsByFont.foreach { (font, start, ids) =>
      val first = (from - start).max(0)
      val last  = (until - start).min(ids.length)
      if first < last then
        val inks = inkOf(font)
        (first until last).foreach(index => inks.addTo(onto, ids(index) & 0xffff))
    }

  def leftEdgeOf(charIndex: Int): Option[Float] =
    Option.when(charIndex >= 0 && charIndex <= xs.length)(edgeAt(charIndex))

  def draw(canvas: Canvas, from: Int, until: Int, x: Float, baseline: Float, paint: Paint): Unit =
    val start = edgeAt(from.max(0).min(xs.length))
    val end   = edgeAt(until.max(0).min(xs.length))
    RangeClip.around(canvas, x, baseline, ascent.abs, end - start) {
      blob.foreach(canvas.drawTextBlob(_, x - start, baseline, paint))
    }

  private def edgeAt(offset: Int): Float = if offset >= xs.length then width else xs(offset)

  private[skia] def release(): Unit = blob.foreach(_.close())

private object RunsStretch:

  /** `Font.metrics` is an inline class over a float array, so its JVM name carries a hash Scala cannot write; the array
    * is looked up by name, ascent being its second element. Without it these stretches cannot be clipped as `TextLine`
    * clips them, so none is made.
    */
  private val metricsOf: Option[MethodHandle] =
    Try(
      MethodHandles
        .publicLookup()
        .findVirtual(classOf[Font], "getMetrics-l-OL_C8", MethodType.methodType(classOf[Array[Float]]))
    ).toOption

  private val AscentIndex = 1

  private[skia] def ascentOf(font: Font): Option[Float] =
    metricsOf.flatMap { handle =>
      val metrics: Object = handle.invoke(font)
      Option(metrics).collect { case values: Array[Float] if values.length > AscentIndex => values(AscentIndex) }
    }

  /** `None` unless the shaper gave exactly one glyph to each of the `runs`' characters, in order. */
  def of(runs: Vector[(Int, Font)], collector: GlyphCollector): Option[RunsStretch] =
    val length = runs.map(_._1).sum
    Option
      .when(collector.glyphs.length == length && collector.clusters.toSeq == (0 until length)) {
        val fonts = runs.flatMap((count, font) => Vector.fill(count)(font))
        fonts.distinct.traverse(ascentOf).map(_.minOption.getOrElse(0f)).map { ascent =>
          val builder = new TextBlobBuilder()
          val groups  = groupsOf(fonts)
          groups.foreach { (font, from, until) =>
            val _ = appendRun(builder, font, collector.glyphs.slice(from, until), collector.xs.slice(from, until))
          }
          val glyphsByFont = groups.toList.map((font, from, until) => (font, from, collector.glyphs.slice(from, until)))
          new RunsStretch(Option(builder.build()), collector.xs, collector.width, ascent, glyphsByFont)
        }
      }
      .flatten

  /** Maximal stretches of consecutive characters in the same font, as (font, from, until). */
  private def groupsOf(fonts: Vector[Font]): Vector[(Font, Int, Int)] =
    fonts.zipWithIndex.foldLeft(Vector.empty[(Font, Int, Int)]) {
      case (groups, (font, index)) =>
        groups.lastOption match
          case Some((previous, from, _)) if previous eq font => groups.dropRight(1) :+ ((font, from, index + 1))
          case _                                             => groups :+ ((font, index, index + 1))
    }

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  private def appendRun(builder: TextBlobBuilder, font: Font, glyphs: Array[Short], xs: Array[Float]): TextBlobBuilder =
    builder.appendRunPosH(font, glyphs, xs, 0f, null)

/** Shapes stretches and remembers them, found by text and font. Two generations stand in for an eviction order, as in
  * the shaping a surface draws and layout measures. Shaping runs under one lock because a Skia `Shaper` holds state
  * between calls.
  */
final class SkiaShapedTextCache(
    capacityPerGeneration: Int = SkiaShapedTextCache.DefaultCapacity,
    warmup: WarmupStats = new WarmupStats(),
    fallbacks: FallbackFonts = FallbackFonts.system,
    bidiFallbacks: FallbackFonts = FallbackFonts.systemByFamily
) extends ShapeTraffic:
  import SkiaShapedTextCache.*

  private val shaper     = timed(warmup.shaperMade)(Shaper.Companion.make())
  private val current    = new java.util.concurrent.atomic.AtomicReference(new Stretches())
  private val previous   = new java.util.concurrent.atomic.AtomicReference(new Stretches())
  private val shapedN    = new java.util.concurrent.atomic.AtomicLong(0)
  private val lineN      = new java.util.concurrent.atomic.AtomicLong(0)
  private val graphemeN  = new java.util.concurrent.atomic.AtomicLong(0)
  private val promotedN  = new java.util.concurrent.atomic.LongAdder()
  private val lookupN    = new java.util.concurrent.atomic.LongAdder()
  private val evictedN   = new java.util.concurrent.atomic.LongAdder()
  private val shapeLock  = new Object
  private val rotateLock = new Object

  def shapings: Long = shapedN.get()

  def promotions: Long = promotedN.sum()

  /** Every `stretchOf` call: the lookups that were answered are `lookups - shapings`. */
  def lookups: Long = lookupN.sum()

  /** Stretches a rotation dropped from the older generation, so held by neither generation any more. */
  def evictions: Long = evictedN.sum()

  /** How many of those went through Skiko's `TextLine`, the slow path. */
  private[skia] def lineShapings: Long = lineN.get()

  /** Stretches shaped grapheme by grapheme ([[shapeByGrapheme]]), which segments the text first. */
  private[skia] def graphemeShapings: Long = graphemeN.get()

  private def timed[A](record: Long => Unit)(work: => A): A =
    val started = System.nanoTime()
    val result  = work
    record(System.nanoTime() - started)
    result

  def stretchOf(text: String, font: ShapingFont): SkiaShapedStretch =
    lookupN.increment()
    val key = Key(text, font)
    Option(current.get.get(key)).getOrElse {
      Option(previous.get.get(key)).fold(shapeAndRemember(key))(promote(key, _))
    }

  /** What `read` finds in the stretch of `text`: the remembered one when the text was drawn, otherwise one shaped for
    * the reading alone and freed after it, so measuring text that is never drawn neither counts as a shaping nor fills
    * the cache and the native heap with stretches nothing draws.
    */
  private[skia] def reading[A](text: String, font: ShapingFont)(read: SkiaShapedStretch => A): A =
    val key = Key(text, font)
    Option(current.get.get(key)).orElse(Option(previous.get.get(key))) match
      case Some(stretch) => read(stretch)
      case None =>
        val stretch = shapeLock.synchronized(shape(text, font))
        try read(stretch)
        finally stretch.release()

  private def shapeAndRemember(key: Key): SkiaShapedStretch =
    val _ = shapedN.incrementAndGet()
    remember(key, timed(warmup.shaped)(shapeLock.synchronized(shape(key.text, key.font))))

  private def promote(key: Key, stretch: SkiaShapedStretch): SkiaShapedStretch =
    promotedN.increment()
    remember(key, stretch)

  private def remember(key: Key, stretch: SkiaShapedStretch): SkiaShapedStretch =
    rotateLock.synchronized {
      if current.get.size >= capacityPerGeneration then
        evictedN.add(previous.get.size.toLong)
        previous.set(current.get)
        current.set(new Stretches())
      val _ = current.get.put(key, stretch)
    }
    stretch

  private def shape(text: String, font: ShapingFont): SkiaShapedStretch =
    if text.forall(_ < FirstCharNeedingScriptRuns) then shapeLatin(text, font)
    else if BidiShaping.shapesAsRuns(text) then shapeBidi(text, font)
    else
      shapeWithRuns(text, font)
        .orElse(shapeByGrapheme(text, font))
        .getOrElse(
          if text.contains('\t') then shapeTabbedLine(text, font) else shapeLine(text, font)
        )

  /** Text of plain characters and a few simple symbols, shaped with the font runs `TextLine` would choose; `None` when
    * it is not such text or a character has no font.
    */
  private def shapeWithRuns(text: String, font: ShapingFont): Option[SkiaShapedStretch] =
    Option.when(FallbackRuns.eligible(text))(text).flatMap { _ =>
      FallbackRuns.runsFor(text, font.font, fallbacks).flatMap { runs =>
        val collector = new GlyphCollector()
        val ends      = runs.scanLeft(0)(_ + _._1).drop(1)
        shaper.shape(
          text,
          runs.zip(ends).map((run, end) => FontRun(end, run._2)).iterator.asJava,
          Iterator.single(BidiRun(text.length, 0)).asJava,
          Iterator.single(ScriptRun(text.length, "Latn")).asJava,
          Iterator.single(LanguageRun(text.length, "en")).asJava,
          font.options,
          Float.MaxValue,
          collector
        )
        val stretch: Option[SkiaShapedStretch] = RunsStretch.of(runs, collector)
        // A ligature gives two characters one glyph, which `RunsStretch` does not model. A row of Latin text and general
        // punctuation (curly quotes, dashes, the ellipsis) is laid out from the same shaping by cluster instead, each
        // character a grapheme of its own, rather than segmented and shaped again (#3397). Other scripts keep the
        // grapheme route, which shapes them in their own script runs; CR LF is one grapheme, so it keeps it too.
        stretch.orElse(
          Option
            .when(SkiaShapedTextCache.latinWithPunctuation(text))(
              runs.zip(ends).map((run, end) => (end, run._2))
            )
            .flatMap(fonts => ClusterStretch.of(text, collector.frozen, fonts, Array.range(0, text.length + 1)))
        )
      }
    }

  /** Text of any other left-to-right script, shaped with the runs `TextLine` would choose; `None` for the text
    * [[GraphemeRuns]] refuses.
    */
  private def shapeByGrapheme(text: String, font: ShapingFont): Option[SkiaShapedStretch] =
    GraphemeRuns.of(text, font.font, fallbacks).flatMap { runs =>
      val _         = graphemeN.incrementAndGet()
      val collector = new GlyphCollector()
      shaper.shape(
        text,
        runs.fonts.map((end, runFont) => FontRun(end, runFont)).iterator.asJava,
        runs.levels.map((end, level) => BidiRun(end, level)).iterator.asJava,
        runs.scripts.map((end, script) => ScriptRun(end, script)).iterator.asJava,
        Iterator.single(LanguageRun(text.length, "en")).asJava,
        font.options,
        Float.MaxValue,
        collector
      )
      ClusterStretch.of(text, collector.frozen, runs)
    }

  private[skia] def shapeLine(text: String, font: ShapingFont): SkiaShapedStretch =
    val _ = lineN.incrementAndGet()
    new LineStretch(TextLine.Companion.make(text, font.font, font.options), text.length)

  /** A line with tabs, shaped as a line for each stretch between them with each tab at the advance the base font's own
    * shaping gives it: Skia's line sends a tab to a fallback font, wider than every other path draws it (#3123).
    */
  private[skia] def shapeTabbedLine(text: String, font: ShapingFont): SkiaShapedStretch =
    val tab = shapeLatin("\t\t", font)
    val advance =
      try tab.leftEdgeOf(1).getOrElse(0f)
      finally tab.release()
    val _ = lineN.incrementAndGet()
    TabbedLineStretch(text, advance, piece => TextLine.Companion.make(piece, font.font, font.options))

  /** Text that reads right to left somewhere, shaped in bidi and script runs so its glyphs come out in visual order,
    * each character in the font that has it: the base font where it can, a fallback font where it cannot.
    */
  private def shapeBidi(text: String, font: ShapingFont): SkiaShapedStretch =
    val end       = text.length
    val runs      = BidiShaping.fontRuns(text, font.font, bidiFallbacks)
    val fonts     = BidiShaping.fontsOf(runs)
    val collector = new GlyphCollector()
    shaper.shape(
      text,
      BidiShaping.skiaFontRuns(runs).iterator.asJava,
      BidiShaping.levelRuns(text).iterator.asJava,
      BidiShaping.scriptRuns(text).iterator.asJava,
      Iterator.single(LanguageRun(end, "en")).asJava,
      font.options,
      Float.MaxValue,
      collector
    )
    new GlyphStretch(font.font, end, collector.glyphs, collector.xs, collector.clusters, fonts(_))

  private def shapeLatin(text: String, font: ShapingFont): SkiaShapedStretch =
    val end       = text.length
    val collector = new GlyphCollector()
    shaper.shape(
      text,
      Iterator.single(FontRun(end, font.font)).asJava,
      Iterator.single(BidiRun(end, 0)).asJava,
      Iterator.single(ScriptRun(end, "Latn")).asJava,
      Iterator.single(LanguageRun(end, "en")).asJava,
      font.options,
      Float.MaxValue,
      collector
    )
    new GlyphStretch(font.font, end, collector.glyphs, collector.xs, collector.clusters, _ => font.font)

object SkiaShapedTextCache:

  val DefaultCapacity: Int = 2048

  /** Whether `drawString`, which maps characters to glyphs and shapes nothing, would draw `text` as it should.
    * Ligatures and kerning are asked of the font by the layout attributes on the AWT font; combining marks and scripts
    * that join or reorder need the shaper whatever the attributes say.
    */
  def worthShaping(font: FontSpec, text: String): Boolean =
    font.carriesLayoutAttributes || text.exists(_ >= FirstCharNeedingScriptRuns)

  /** Below the combining marks, left-to-right Latin runs are all the explicit-run shaper is asked for. */
  private val FirstCharNeedingScriptRuns = '̀'

  /** Whether `text` is all below the combining marks, which is what decides whether a stretch of it is shaped here or
    * by Skiko's `TextLine`.
    */
  private[ui] def shapedByLatinRuns(text: String): Boolean = text.forall(_ < FirstCharNeedingScriptRuns)

  /** Whether `text` is Latin text and general punctuation (curly quotes, dashes, the ellipsis) without a tab or CR,
    * which the font runs shape as one Latin run and lay out by glyph or by cluster from that one shaping (#3397).
    */
  private[skia] def latinWithPunctuation(text: String): Boolean =
    text.indexOf('\t') < 0 && text.indexOf('\r') < 0 &&
      text.forall(c => c < FirstCharNeedingScriptRuns || (c >= '\u2000' && c <= '\u206f'))

  /** Whether `text` is drawn from one Latin run in `font`, the way Latin text is shaped: it is
    * [[latinWithPunctuation]], the font runs would give it, and `font` has a glyph for each of its punctuation marks,
    * so they give it one run.
    */
  private[skia] def drawnAsOneLatinRun(text: String, font: Font): Boolean =
    latinWithPunctuation(text) && FallbackRuns.eligible(text) &&
      text.forall(c => c < FirstCharNeedingScriptRuns || font.getTypeface.getUTF32Glyph(c.toInt) != 0)

  final private case class Key(text: String, font: ShapingFont)

  private type Stretches = ConcurrentHashMap[Key, SkiaShapedStretch]

/** The runs Skia's shaper is given for text that reads right to left somewhere: the bidi level of each stretch of it
  * and the script of each, so the shaper reorders the runs into visual order and shapes each in its direction. The
  * glyphs the draw path paints and the glyphs the measurer measures are both shaped from these runs.
  */
private[skia] object BidiShaping:

  /** Whether `text` has a right-to-left character and nothing Skiko's `TextLine` is better at (emoji sequences). */
  def shapesAsRuns(text: String): Boolean = readsRightToLeft(text) && !text.exists(Character.isSurrogate)

  def readsRightToLeft(text: String): Boolean =
    text
      .codePoints()
      .anyMatch(codePoint =>
        Character.getDirectionality(codePoint) match
          case Character.DIRECTIONALITY_RIGHT_TO_LEFT | Character.DIRECTIONALITY_RIGHT_TO_LEFT_ARABIC => true
          case _                                                                                      => false
      )

  /** The font of each stretch of `text`: the base font for the characters it has, the fallback font the system chooses
    * for the ones it lacks; a single base-font run when some character has no font at all.
    */
  def fontRuns(text: String, base: Font, fallbacks: FallbackFonts): Vector[(Int, Font)] =
    FallbackRuns.runsFor(text, base, fallbacks, spacesJoinRun = false).getOrElse(Vector((text.length, base)))

  /** The font of every character, from the runs [[fontRuns]] gives. */
  def fontsOf(runs: Vector[(Int, Font)]): Vector[Font] = runs.flatMap((count, font) => Vector.fill(count)(font))

  def skiaFontRuns(runs: Vector[(Int, Font)]): Vector[FontRun] =
    runs.scanLeft(0)(_ + _._1).drop(1).zip(runs).map((end, run) => FontRun(end, run._2))

  def levelRuns(text: String): Vector[BidiRun] = levels(text).map((end, level) => BidiRun(end, level))

  /** Each bidi run's end and level. */
  def levels(text: String): Vector[(Int, Int)] =
    val bidi = java.text.Bidi(text, java.text.Bidi.DIRECTION_DEFAULT_LEFT_TO_RIGHT)
    Vector.tabulate(bidi.getRunCount)(run => (bidi.getRunLimit(run), bidi.getRunLevel(run)))

  /** A script run for each stretch of one script; what has no script of its own (spaces, digits, punctuation) takes the
    * script before it, or the one after it at the start of the text.
    */
  def scriptRuns(text: String): Vector[ScriptRun] =
    val own: Vector[Option[String]] = text.toVector.map { char =>
      Character.UnicodeScript.of(char) match
        case Character.UnicodeScript.HEBREW                                     => Some("Hebr")
        case Character.UnicodeScript.ARABIC                                     => Some("Arab")
        case Character.UnicodeScript.COMMON | Character.UnicodeScript.INHERITED => None
        case _                                                                  => Some("Latn")
    }
    val first = own.flatten.headOption.getOrElse("Latn")
    val tags  = own.scanLeft(first)((previous, tag) => tag.getOrElse(previous)).drop(1)
    tags.indices
      .filter(index => index == tags.length - 1 || tags(index + 1) != tags(index))
      .toVector
      .map(index => ScriptRun(index + 1, tags(index)))
