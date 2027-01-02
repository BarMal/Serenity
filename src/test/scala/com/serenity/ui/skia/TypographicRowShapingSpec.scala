package com.serenity.ui.skia

import com.serenity.ui.layout.TextMeasurer.LineFonts
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Prose rows with curly quotes, dashes and an ellipsis (#3397): the measurer must place every caret where the row is
  * drawn, and should not draw a row to measure it when the face it is drawn in has a glyph for each of those
  * characters.
  */
class TypographicRowShapingSpec extends AnyFlatSpec with Matchers:

  private val rows = Vector(
    "don’t, rock’n’roll and the writers’ room",
    "“Fine,” she said — and then, “fifty… no, fifty-five.”",
    "He kept the map folded in his pocket — he preferred asking for directions.",
    "’ffi and fl— beside “A” and T—the end",
    "The miller’s cart stood in the yard, its wheels thick with last week’s mud.",
    "The lamps along the harbour came on one by one… and then, all at once, the rest.",
    "a dash – an en dash — an em dash -> an arrow and a hyphen-ated word"
  )

  /** Every face the application bundles for text, in each style, with ligatures off and on. */
  private val specs: Vector[FontSpec] =
    BundledFaces.Fonts
      .filterNot(font => font.family.contains("Icons") || font.family.contains("Emoji"))
      .flatMap(font =>
        List(false, true).map(ligatures =>
          FontSpec(font.family, font.family, 15f, font.bold, font.italic, ligatures, strikethrough = false)
        )
      )
      .toVector
      .distinct

  /** The tolerance between two layouts of one row that a reader would not see. */
  private val InvisiblePx = 1.0f

  private def measured(memos: ShapingMemos = new ShapingMemos()) =
    val faces     = new SkiaFontCache()
    val stretches = new SkiaShapedTextCache(fallbacks = FallbackFonts.unavailable)
    (faces, stretches, new SkiaTextMeasurer(faces, stretches, memos = memos))

  /** The carets a drawn row puts each character at: a cluster's characters are spread from its origin to the next. */
  private def drawnCarets(text: String, stretch: SkiaShapedStretch): Vector[Float] =
    val edges = (0 to text.length).map(index => stretch.leftEdgeOf(index).getOrElse(0.0f))
    val starts = Array.tabulate(text.length)(index =>
      if index == 0 || edges(index) > edges(index - 1) then edges(index) else Float.NaN
    )
    CaretSpread.carets(text.length, starts, edges(text.length)).toVector

  "Measuring a row with typographic punctuation" should "place every caret where the row is drawn, in every bundled face" in {
    val (faces, stretches, measurer) = measured()
    val wrong = for
      spec <- specs
      text <- rows
      carets = measurer.exactCaretXs(text, 0, LineFonts(spec, Vector.empty)).toVector
      drawn  = stretches.reading(text, faces.faceFor(spec).shaping)(drawnCarets(text, _))
      apart  = carets.zip(drawn).map((a, b) => math.abs(a - b)).max
      if apart > 0.001f
    yield s"${spec.family} bold=${spec.bold} italic=${spec.italic} liga=${spec.ligatures} '$text': $apart px"
    wrong shouldBe empty
  }

  it should "draw each row within a pixel of where Skia's own line layout puts it" in {
    val (faces, stretches, _) = measured()
    val shifts = for
      spec <- specs
      text <- rows
      font  = faces.faceFor(spec).shaping
      drawn = stretches.reading(text, font)(stretch => (0 to text.length).map(stretch.leftEdgeOf(_).getOrElse(0.0f)))
      line  = stretches.shapeLine(text, font)
      reference =
        try (0 to text.length).map(line.leftEdgeOf(_).getOrElse(0.0f))
        finally line.release()
    yield (
      s"${spec.family} bold=${spec.bold} italic=${spec.italic} liga=${spec.ligatures}",
      drawn.zip(reference).map((a, b) => math.abs(a - b)).max
    )
    val worst = shifts.groupMapReduce(_._1)(_._2)(math.max).toVector.sortBy(-_._2)
    info(worst.take(8).map((face, px) => f"$face: $px%.2f px").mkString("largest shift from TextLine: ", "; ", ""))
    all(worst.map(_._2)) should be <= InvisiblePx
  }

  it should "be drawn from its font runs, not grapheme by grapheme, when a ligature is in it" in {
    val (faces, stretches, _) = measured()
    val ligating = specs.filter(_.ligatures).filter { spec =>
      val font = faces.faceFor(spec).shaping.font
      val blob = org.jetbrains.skia.shaper.Shaper.Companion.make()
      try Option(blob.shape("fi", font)).exists(_.getGlyphs.length < 2)
      finally blob.close()
    }
    ligating should not be empty
    ligating.foreach(spec => rows.foreach(text => stretches.reading(text, faces.faceFor(spec).shaping)(_ => ())))
    stretches.graphemeShapings shouldBe 0L
  }

  it should "be measured without drawing it when the face has a glyph for each of those characters" in {
    val memos            = new ShapingMemos()
    val (_, _, measurer) = measured(memos)
    specs.foreach(spec => rows.foreach(text => measurer.exactCaretXs(text, 0, LineFonts(spec, Vector.empty))))
    memos.drawn.size shouldBe 0
  }
