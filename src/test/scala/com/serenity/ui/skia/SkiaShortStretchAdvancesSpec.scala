package com.serenity.ui.skia

import java.awt.Font

import com.serenity.testkit.AwtFonts
import com.serenity.ui.layout.GlyphAdvances
import com.serenity.ui.layout.TextMeasurer.LineFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A keystroke re-measures only the few characters around its edit, so a font's ASCII table answers short stretches too
  * once it has been read. What it answers must be exactly what shaping the stretch says, in every bundled family, with
  * and without ligatures, across kerning pairs and ligature sequences; a stretch the table cannot answer exactly (a
  * character outside printable ASCII, a pair the font does not set glyph for glyph) is shaped.
  */
class SkiaShortStretchAdvancesSpec extends AnyFlatSpec with Matchers:

  private val Families =
    Vector("Monaspace Neon Var", "Monaspace Neon", "Courier Prime", "Noto Sans", "Noto Emoji", "Material Icons Round")

  private val ShortStretches = Vector(
    "a",
    "x ",
    "lorem",
    "ipsum,",
    " dolor ",
    "AV",
    "To",
    "Wa.",
    "Ty, Yo",
    "LT",
    "fi",
    "ffl",
    "office",
    "->",
    "=>",
    "!=",
    "===",
    "<=>",
    "/*",
    "www",
    "::",
    "--",
    "home",
    "search",
    "settings",
    "caf\u00e9",
    "na\u00efve",
    "a\u2013b",
    "x\u00a0y",
    "Hello, W",
    "(1 + 2) * 3",
    "{ case x => }",
    "the quick brown fox ju"
  )

  private def paragraph(seed: Long): String =
    val random = new scala.util.Random(seed)
    Vector.fill(60)(random.alphanumeric.take(1 + random.nextInt(9)).mkString).mkString(" ").capitalize + "."

  private def measurer(): (SkiaTextMeasurer, ShapingMemos) =
    val faces     = TestBundledTypefaces.cacheWithInter()
    val stretches = new SkiaShapedTextCache(ligaturesOf = faces.ligaturesOf)
    val memos     = new ShapingMemos()
    (new SkiaTextMeasurer(faces, stretches, memos = memos), memos)

  private def fontsOf(family: String, ligatures: Boolean): LineFonts =
    LineFonts(AwtFonts.spec(Font(family, Font.PLAIN, 14)).copy(ligatures = ligatures), Vector.empty)

  /** A measurer whose table for `fonts` has been read, as one is once a document has been measured in it. */
  private def withTable(fonts: LineFonts): (SkiaTextMeasurer, Boolean) =
    val (warm, memos) = measurer()
    (1000L to 1060L).foreach(seed => warm.advances(paragraph(seed), 0, paragraph(seed).length, 0, fonts))
    memos.asciiReads.values.forEach(_.get(30, java.util.concurrent.TimeUnit.SECONDS): Unit)
    (warm, !memos.asciiTables.isEmpty)

  /** Everything a row layout reads off a measure, per character. */
  private def readings(measured: GlyphAdvances): Vector[(Float, Float, Boolean, Boolean)] =
    val carets   = measured.caretsFrom(0, measured.length)
    val kernings = measured.kerningsFrom(0, measured.length)
    Vector.tabulate(measured.length)(index =>
      (
        carets(index),
        kernings(index),
        measured.isContextFree(index, index + 1),
        measured.isMeasurable(index, index + 1)
      )
    )

  for
    family    <- Families
    ligatures <- Vector(false, true)
  do
    s"A short stretch in $family${if ligatures then " with ligatures" else ""}" should
      "measure exactly as shaping it does, once the font's table has been read" in {
        val fonts             = fontsOf(family, ligatures)
        val (warm, tableRead) = withTable(fonts)
        val (shaping, _)      = measurer()
        val stretches         = ShortStretches ++ ShortStretches.map(stretch => s"$stretch ")
        val disagreements = stretches.filterNot { stretch =>
          readings(warm.advances(stretch, 0, stretch.length, 0, fonts)) ==
            readings(shaping.advances(stretch, 0, stretch.length, 0, fonts))
        }
        (tableRead, disagreements) shouldBe ((true, Vector.empty))
      }

  for family <- Vector("Noto Sans", "Courier Prime", "Monaspace Neon") do
    s"A short stretch of plain words in $family" should "be measured off the font's table, without shaping it" in {
      val fonts             = fontsOf(family, ligatures = false)
      val (warm, tableRead) = withTable(fonts)
      val words             = Vector("lorem", "ipsum ", "dolor sit", "amet, con", "sectetur")
      val before            = warm.shaperRuns
      words.foreach(word => warm.advances(word, 0, word.length, 0, fonts))
      (tableRead, warm.shaperRuns - before) shouldBe ((true, 0L))
    }
