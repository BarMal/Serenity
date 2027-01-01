package com.serenity.ui.layout

import com.serenity.state.models.{TextCaretStop, TextVisualLine}
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.layout.TextCaretMeasurement.singleFontResolver
import com.serenity.ui.layout.TextMeasurer.LineFonts
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.skia.SkiaTextMeasurer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The bundled prose font draws fi, fl and ff as one glyph with its ligatures on, the default for prose. A row holding
  * one is still fitted from the paragraph's measured advances, the ligature's width spread evenly over its characters
  * as carets inside a ligature are placed, rather than by the per-row search that shapes ever-longer candidates; and it
  * is cut where that search cuts it.
  */
class LigatureClusterMeasurementSpec extends AnyFlatSpec with Matchers:

  private val tolerance = 0.02f

  private val prose1x = BundledFontSpecs.notoSans(14f).copy(ligatures = true)
  private val prose2x = BundledFontSpecs.notoSans(28f).copy(ligatures = true)

  private val ligatureWords = Vector("first", "file", "field", "floor", "off", "offer", "different", "baffle", "affix")

  private val paragraph =
    "The first file in the office was filled with fine flour, and off to the left a baffled officer found the field " +
      "notes flapping. Different offers fluttered in; she affixed each one, fifty in all, before the final flight."

  private def resolver(font: FontSpec) = singleFontResolver(font)

  private def exactCarets(text: String, font: FontSpec): Vector[Float] =
    TestMeasure.measurer.exactCaretsAndEdges(text, 0, LineFonts(font, Vector.empty))._1.toVector

  private def advancesOf(text: String, font: FontSpec): GlyphAdvances =
    GlyphAdvances.measure(text, 0, text.length, 0, resolver(font), TestMeasure.measurer)

  private def legacyRows(text: String, widthPx: Int, font: FontSpec): Vector[TextVisualLine] =
    LegacyLineMeasurement.wrap(text, 0, widthPx, resolver(font), measuredLayout = true, TestMeasure.cellMetrics(font))

  private def assertSameStops(actual: Vector[TextCaretStop], expected: Vector[TextCaretStop]): Unit =
    actual.map(_.column) shouldBe expected.map(_.column)
    actual.zip(expected).foreach((stop, reference) => stop.xPx shouldBe reference.xPx +- tolerance)

  private def assertSameRows(actual: Vector[TextVisualLine], expected: Vector[TextVisualLine]): Unit =
    actual.map(row => (row.startColumn, row.endColumn, row.text)) shouldBe
      expected.map(row => (row.startColumn, row.endColumn, row.text))
    actual.zip(expected).foreach { (row, reference) =>
      withClue(s"row '${row.text}': ") {
        row.widthPx shouldBe reference.widthPx +- tolerance
        assertSameStops(row.caretStops, reference.caretStops)
      }
    }

  /** Wraps `text` as layout does and reports how many rows it measured by shaping them whole. */
  private def wrapped(text: String, widthPx: Int, font: FontSpec): (Vector[TextVisualLine], Long) =
    val cache = TestMeasure.wrapCache()
    val rows  = TextLayoutSnapshot.boundedVisualLinesForText(text, 0, widthPx, font, wrapCache = cache)
    (rows, cache.layoutMemos.exactMeasurements)

  "the fixture" should "draw fi, fl and ff as one glyph each, or these specs prove nothing" in {
    val measurer = new SkiaTextMeasurer(TestMeasure.faces)
    Vector(prose1x, prose2x).foreach { font =>
      measurer.clusterStarts("a fi", font) shouldBe Vector(0, 1, 2)
      measurer.clusterStarts("a fl", font) shouldBe Vector(0, 1, 2)
      measurer.clusterStarts("a ff", font) shouldBe Vector(0, 1, 2)
    }
  }

  "A word holding a ligature" should "be measurable from its advances, at the carets shaping it gives" in
    Vector(prose1x, prose2x).foreach { font =>
      ligatureWords.foreach { word =>
        val text     = s"the $word word"
        val advances = advancesOf(text, font)
        withClue(s"'$text' at ${font.sizePt}pt: ") {
          advances.isMeasurable(0, text.length) shouldBe true
          advances
            .caretsFrom(0, text.length)
            .toVector
            .zip(exactCarets(text, font))
            .foreach((summed, shaped) => summed shouldBe shaped +- tolerance)
        }
      }
    }

  private val literata =
    FontSpec("Literata", "Literata Regular", 14f, bold = false, italic = false, ligatures = true, strikethrough = false)

  "A ligature kerned against the next character" should "be measurable, its kerning kept as a kerned pair's is" in {
    val measurer = new SkiaTextMeasurer(TestMeasure.faces)
    measurer.clusterStarts("The", literata) shouldBe Vector(0, 2)
    Vector(("She said The end. Then they left.", literata), ("He set off. Then off, then off!", prose1x)).foreach {
      (text, font) =>
        val advances = advancesOf(text, font)
        withClue(s"'$text' in ${font.family}: ") {
          advances.isMeasurable(0, text.length) shouldBe true
          advances
            .caretsFrom(0, text.length)
            .toVector
            .zip(exactCarets(text, font))
            .foreach((summed, shaped) => summed shouldBe shaped +- tolerance)
        }
    }
  }

  it should "wrap where the exact search does, a row ending after the ligature free of the kerning" in
    Vector(150, 190, 240, 330).foreach { widthPx =>
      val text = "The theory of The Thing: then They Thought the others The whole of it. The end, thereafter"
      withClue(s"at $widthPx px: ") {
        assertSameRows(wrapped(text, widthPx, literata)._1, legacyRows(text, widthPx, literata))
      }
    }

  private def bundledProse(family: String, face: String): FontSpec =
    FontSpec(family, face, 14f, bold = false, italic = false, ligatures = true, strikethrough = false)

  private val proseFaces = Vector(
    prose1x,
    bundledProse("Noto Serif", "Noto Serif Regular"),
    literata,
    bundledProse("Newsreader 16pt", "Newsreader 16pt Regular")
  )

  "Every range the advances call measurable" should "have the carets shaping that range alone gives it" in {
    val measurer = new SkiaTextMeasurer(TestMeasure.faces)
    val text     = "The off, the off) and off. Fifty fine flights; baffle it, affix Them after ft."
    proseFaces.foreach { font =>
      withClue(s"${font.family}: ")(measurer.clusterStarts("a fi", font) shouldBe Vector(0, 1, 2))
      val advances = advancesOf(text, font)
      for
        from  <- 0 until text.length
        until <- from + 1 to text.length
        if advances.isMeasurable(from, until)
      do
        val summed = advances.caretsFrom(from, until - from).toVector
        val shaped = exactCarets(text.substring(from, until), font)
        withClue(s"${font.family} [$from, $until) '${text.substring(from, until)}': ") {
          summed.zip(shaped).foreach((caret, exact) => caret shouldBe exact +- tolerance)
        }
    }
  }

  it should "not be context-free, as its characters are shaped with their neighbours" in {
    val text = "the first word"
    advancesOf(text, prose1x).isContextFree(0, text.length) shouldBe false
  }

  "A cut inside a ligature" should "leave either side unmeasurable, as a row cut there shapes its half alone" in {
    val text     = "a first"
    val f        = text.indexOf('f')
    val advances = advancesOf(text, prose1x)
    advances.isMeasurable(0, f + 1) shouldBe false
    advances.isMeasurable(f + 1, text.length) shouldBe false
    advances.isMeasurable(0, f) shouldBe true
    advances.isMeasurable(f, text.length) shouldBe true
  }

  "A paragraph full of ligatures" should "wrap where the exact search does, with no row shaped whole" in
    Vector((prose1x, 1), (prose2x, 2)).foreach { (font, scale) =>
      // None of these widths falls within DecisionGuardPx of a row's edge, where the search is taken on purpose.
      Vector(180, 233, 300, 400, 560).map(_ * scale).foreach { widthPx =>
        val (rows, exact) = wrapped(paragraph, widthPx, font)
        withClue(s"at ${font.sizePt}pt, $widthPx px: ") {
          assertSameRows(rows, legacyRows(paragraph, widthPx, font))
          exact shouldBe 0L
        }
      }
    }

  "A soft wrap on the word after a ligature" should "cut where the exact search does, whether that word just fits or just overflows" in
    Vector(prose1x, prose2x).foreach { font =>
      val text = "She read the first chapter twice over"
      // The row keeps "chapter" only when the space after it fits too: a break comes after the space, not before it.
      val fitsTo = text.indexOf(" twice") + 1
      val edge =
        TestMeasure.measurer.exactCaretsAndEdges(text.substring(0, fitsTo), 0, LineFonts(font, Vector.empty))._2
      val rowEdge  = edge(edge.length - 1)
      val justFits = math.ceil(rowEdge.toDouble + 0.1).toInt
      val overflow = math.floor(rowEdge.toDouble - 0.1).toInt
      Vector(justFits -> true, overflow -> false).foreach { (widthPx, chapterOnFirstRow) =>
        val (rows, _) = wrapped(text, widthPx, font)
        withClue(s"at ${font.sizePt}pt, $widthPx px (edge $rowEdge): ") {
          assertSameRows(rows, legacyRows(text, widthPx, font))
          rows.headOption.exists(_.text.contains("chapter")) shouldBe chapterOnFirstRow
        }
      }
    }

  "A word too long for its row" should "break inside it with the carets the exact search gives, ligature or not" in
    Vector((prose1x, 1), (prose2x, 2)).foreach { (font, scale) =>
      val text = "an unbaffledfluffifiedofficefulfilfflfi word"
      Vector(40, 57, 71, 90).map(_ * scale).foreach { widthPx =>
        withClue(s"at ${font.sizePt}pt, $widthPx px: ") {
          assertSameRows(wrapped(text, widthPx, font)._1, legacyRows(text, widthPx, font))
        }
      }
    }
