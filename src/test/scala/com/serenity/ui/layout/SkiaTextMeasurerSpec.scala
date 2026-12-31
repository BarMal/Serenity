package com.serenity.ui.layout

import com.serenity.testkit.TestFontSpecs
import com.serenity.ui.layout.TextMeasurer.LineFonts
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.skia.{SkiaFontCache, SkiaTextMeasurer}

/** [[SkiaTextMeasurer]] keeps the measurer contract: on the bundled fonts and on a system sans, over generated text
  * with kerning pairs, ligatures, combining marks, emoji clusters and right-to-left words.
  */
class SkiaTextMeasurerSpec extends TextMeasurerContract:

  // Two measurers with their own caches, so "alike" properties compare a warm one with a cold one at the same key.
  private val first  = new SkiaTextMeasurer(new SkiaFontCache())
  private val second = new SkiaTextMeasurer(new SkiaFontCache())

  protected def measurers: Vector[TextMeasurer] = Vector(first, second)

  protected def fonts: Vector[FontSpec] =
    TextMeasureCorpus.fonts.map(pinned => pinned.spec) :+
      TestFontSpecs.logical("SansSerif", 13f)

  property(
    "Skiko's font metrics are still answered, and a 14 pt font's cell has an ascent inside a plausible line height"
  ) {
    SkiaTextMeasurer.hasVerticalMetrics shouldBe true
    TextMeasureCorpus.fonts.foreach { pinned =>
      val cell = first.cellMetrics(pinned.spec)
      withClue(pinned.label) {
        cell.lineHeight should (be > 8 and be < 40)
        cell.ascent should (be >= 1 and be < cell.lineHeight)
        cell.charWidth should (be >= 5 and be < 25)
      }
    }
  }

  property("text after a character the font lacks is cut only where the font alone could be cut") {
    val inter = TextMeasureCorpus.fonts.map(_.spec).find(_.family == "Inter").getOrElse(fail("no Inter"))
    // The full stop is drawn in the font of the character before it, where the Y does not kern with it. In a row of its
    // own it is drawn in Inter, where it does.
    val text  = "\u65e5.Y"
    val alone = first.rawCaretXs(".Y", 0, LineFonts(inter, Vector.empty))

    first.isShapingCut(".Y", 1, inter) shouldBe false
    first.isShapingCut(text, 2, inter) shouldBe false
    first.advances(text, 0, text.length, 0, LineFonts(inter, Vector.empty)).caretsFrom(1, 2)(1) shouldBe
      alone(1) +- 0.01f
  }
