package com.serenity.ui.layout

import java.awt.Font

import com.serenity.testkit.AwtFonts
import com.serenity.ui.fonts.FontFallback
import com.serenity.ui.layout.TextMeasureCorpus.PinnedFont
import com.serenity.ui.layout.TextMeasurer.LineFonts
import com.serenity.ui.skia.{SkiaTextMeasurer, TestBundledTypefaces}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the Skia measurer must hold over every line of the text-measure corpus, whatever the numbers are: carets that
  * start at zero, never go back and hold a stop per character, and shapings whose cluster map stays inside the text.
  */
class TextMeasureCorpusSkiaSpec extends AnyFlatSpec with Matchers:

  private val faces    = TestBundledTypefaces.cacheWithInter()
  private val measurer = new SkiaTextMeasurer(faces)

  private val systemFonts = Vector(
    PinnedFont("system_monospaced", Font(Font.MONOSPACED, Font.PLAIN, 14), FontFallback.Default),
    PinnedFont("system_sans_serif", Font(Font.SANS_SERIF, Font.PLAIN, 14), FontFallback.Default),
    PinnedFont("system_serif", Font(Font.SERIF, Font.PLAIN, 14), FontFallback.Default)
  )

  // Layout, not the measurer, decides these lines' columns: it expands tabs, snaps wide and emoji clusters to cells,
  // and only counts the stops of the right-to-left line.
  private val laidOutByLayout = Set("tabs", "cjk", "emoji_clusters", "ltr_rtl")

  "Skia carets" should "start at zero, never go back and hold a stop per character" in {
    for
      pinned <- TextMeasureCorpus.fonts ++ systemFonts
      line   <- TextMeasureCorpus.lines.filterNot(line => laidOutByLayout.contains(line.id))
    do
      val spec   = AwtFonts.spec(pinned.font)
      val carets = measurer.rawCaretXs(line.text, 0, LineFonts(spec, Vector.empty))
      withClue(s"${pinned.label} ${line.id}: ") {
        carets.length shouldBe line.text.length + 1
        carets(0) shouldBe 0.0f
        carets.toVector.sliding(2).forall(pair => pair.length < 2 || pair(0) <= pair(1)) shouldBe true
      }
  }

  "A Skia shaping" should "hold a cluster map that stays inside the text, for every corpus line" in {
    for
      pinned <- TextMeasureCorpus.fonts
      line   <- TextMeasureCorpus.lines
    do
      val spec  = AwtFonts.spec(pinned.font)
      val fonts = LineFonts(spec, Vector.empty)
      val runs  = measurer.itemise(line.text, 0, line.text.length, 0, fonts)
      runs.foreach { run =>
        val shaped = measurer.shape(line.text, 0, run, 0.toByte)
        withClue(s"${pinned.label} ${line.id}: ") {
          shaped.clusters.forall(cluster => cluster >= 0 && cluster < run.endColumn - run.startColumn) shouldBe true
          shaped.glyphs.length should be > 0
        }
      }
  }
