package com.serenity.ui.skia

import cats.syntax.all.*
import org.jetbrains.skia.{Canvas, Font, Paint, Point, TextBlob, TextBlobBuilder}

/** Left-to-right text of any script, shaped in [[GraphemeRuns]]: several characters may share a glyph and a character
  * may have several, so where each character starts is held beside the glyphs. Drawn as [[LineStretch]] draws a line:
  * the whole of it placed so the range starts at `x`, clipped to the range.
  */
final private class ClusterStretch(
    blob: Option[TextBlob],
    private[skia] val glyphs: ShapedGlyphs,
    edges: Array[Float],
    ascent: Float,
    private[skia] val fontRuns: Vector[(Int, Font)]
) extends SkiaShapedStretch:

  def leftEdgeOf(charIndex: Int): Option[Float] =
    Option.when(charIndex >= 0 && charIndex < edges.length)(edges(charIndex))

  def draw(canvas: Canvas, from: Int, until: Int, x: Float, baseline: Float, paint: Paint): Unit =
    val start = edgeAt(from)
    RangeClip.around(canvas, x, baseline, ascent.abs, edgeAt(until) - start) {
      blob.foreach(canvas.drawTextBlob(_, x - start, baseline, paint))
    }

  private def edgeAt(offset: Int): Float = edges(offset.max(0).min(edges.length - 1))

  /** A mark raised or lowered from the baseline has its ink somewhere its font's table does not say. */
  def addInk(from: Int, until: Int, inkOf: Font => InkTable, onto: GlyphTally): Unit =
    if glyphs.offsets.nonEmpty then onto.unknown()
    else
      ClusterStretch.groupsOf(glyphs, fontRuns).foreach { (font, first, last) =>
        val inks = inkOf(font)
        (first until last).foreach { glyph =>
          val char = glyphs.clusters(glyph)
          if char >= from && char < until then inks.addTo(onto, glyphs.glyphs(glyph) & 0xffff)
        }
      }

  private[skia] def release(): Unit = blob.foreach(_.close())

private object ClusterStretch:

  /** `None` when a font does not say how high it reaches. */
  def of(text: String, glyphs: ShapedGlyphs, runs: GraphemeRuns): Option[ClusterStretch] =
    of(text, glyphs, runs.fonts, runs.boundaries)

  /** As above, from the end of each font run and where each grapheme starts and the text ends. */
  def of(
    text: String,
    glyphs: ShapedGlyphs,
    fonts: Vector[(Int, Font)],
    boundaries: Array[Int]
  ): Option[ClusterStretch] =
    fonts.map(_._2).distinct.traverse(RunsStretch.ascentOf).map { ascents =>
      val drawn = withoutTabs(text, glyphs)
      new ClusterStretch(
        blobOf(drawn, fonts),
        drawn,
        edgesOf(glyphs, boundaries),
        ascents.minOption.getOrElse(0f),
        fonts
      )
    }

  /** Most fonts have no glyph for a tab, and would draw the box that says so. */
  private def withoutTabs(text: String, glyphs: ShapedGlyphs): ShapedGlyphs =
    if text.indexOf('\t') < 0 then glyphs
    else
      val kept = glyphs.clusters.indices.filter(glyph => text.charAt(glyphs.clusters(glyph)) != '\t').toArray
      glyphs.copy(
        glyphs = kept.map(glyphs.glyphs(_)),
        xs = kept.map(glyphs.xs(_)),
        clusters = kept.map(glyphs.clusters(_)),
        offsets = if glyphs.offsets.isEmpty then glyphs.offsets else kept.map(glyphs.offsets(_))
      )

  /** The glyphs of each font run, as (font, first glyph, last glyph exclusive). */
  private def groupsOf(glyphs: ShapedGlyphs, fontRuns: Vector[(Int, Font)]): Vector[(Font, Int, Int)] =
    fontRuns
      .scanLeft((Option.empty[Font], 0, 0)) {
        case ((_, _, first), (end, font)) =>
          (Some(font), first, firstGlyphFrom(glyphs.clusters, first, end))
      }
      .collect { case (Some(font), first, last) if first < last => (font, first, last) }

  private def firstGlyphFrom(clusters: Array[Int], start: Int, char: Int): Int =
    val found = clusters.indexWhere(_ >= char, start)
    if found < 0 then clusters.length else found

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  private def blobOf(glyphs: ShapedGlyphs, fontRuns: Vector[(Int, Font)]): Option[TextBlob] =
    val builder = new TextBlobBuilder()
    groupsOf(glyphs, fontRuns).foreach { (font, first, last) =>
      val ids = glyphs.glyphs.slice(first, last)
      val _ =
        if glyphs.offsets.isEmpty then builder.appendRunPosH(font, ids, glyphs.xs.slice(first, last), 0f, null)
        else
          val points = Array.tabulate(last - first)(at => Point(glyphs.xs(first + at), glyphs.yOf(first + at)))
          builder.appendRunPos(font, ids, points, null)
    }
    try Option(builder.build())
    finally builder.close()

  /** Where each character starts, and the text's end. A character inside a grapheme starts where the grapheme does;
    * graphemes drawn as one glyph share its width equally.
    */
  private def edgesOf(glyphs: ShapedGlyphs, boundaries: Array[Int]): Array[Float] =
    val length = boundaries.lastOption.getOrElse(0)
    val starts = Array.fill(length)(Float.NaN)
    glyphs.clusters.indices.foreach { glyph =>
      val char = glyphs.clusters(glyph)
      if starts(char).isNaN then starts(char) = glyphs.xs(glyph)
    }
    val edges = new Array[Float](length + 1)
    edges(length) = glyphs.width

    /** Graphemes from `index` until the next that has a glyph of its own, or the end. */
    @annotation.tailrec
    def nextDrawn(index: Int): Int =
      if index >= boundaries.length - 1 || !starts(boundaries(index)).isNaN then index else nextDrawn(index + 1)

    @annotation.tailrec
    def lay(index: Int): Unit =
      if index < boundaries.length - 1 then
        val next  = nextDrawn(index + 1)
        val left  = if starts(boundaries(index)).isNaN then 0f else starts(boundaries(index))
        val right = if next >= boundaries.length - 1 then glyphs.width else starts(boundaries(next))
        (index until next).foreach { grapheme =>
          val x = left + (right - left) * (grapheme - index) / (next - index)
          java.util.Arrays.fill(edges, boundaries(grapheme), boundaries(grapheme + 1), x)
        }
        lay(next)
    lay(0)
    edges
