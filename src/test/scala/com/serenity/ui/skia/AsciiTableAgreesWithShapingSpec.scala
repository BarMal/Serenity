package com.serenity.ui.skia

import java.util.concurrent.TimeUnit

import scala.util.Random

import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.GlyphAdvances
import com.serenity.ui.layout.TextMeasurer.LineFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Once a font's ASCII table is read it answers in place of shaping, so whatever it answers must be what shaping says:
  * for every bundled family and the host's logical families, with ligatures on and off, over random printable ASCII,
  * real words, the sequences fonts substitute across three or more characters, tabs, and stretches that mix ASCII with
  * other characters. This is the backstop for anything the table's own refusals miss.
  */
class AsciiTableAgreesWithShapingSpec extends AnyFlatSpec with Matchers:

  private val Families = Vector(
    "Monaspace Neon Var",
    "Monaspace Neon",
    "Courier Prime",
    "Noto Sans",
    "Noto Emoji",
    "Material Icons Round",
    "Serif",
    "SansSerif",
    "Monospaced"
  )

  private val Words = Vector(
    "office",
    "baffle",
    "waffle",
    "affix",
    "flaffy",
    "a...b",
    "x///y",
    "...",
    "///",
    "....",
    "wait...",
    "http://x//y",
    "home",
    "search",
    "settings",
    "favorite",
    "delete",
    "add_circle",
    "1x_mobiledata",
    "AVATAR",
    "Typography",
    "WAVE To",
    "fi fl ffi ffl",
    "-->",
    "<!--",
    "===",
    "!==",
    "<=>",
    "|||",
    "::",
    ":::",
    "www",
    "0xFF",
    "1/2",
    "a\tb",
    "rórwv SLL\t",
    "Svd rórwv SLL",
    "caf\u00e9 office",
    "na\u00efve...",
    "x\u00a0y",
    "a\u2013b",
    "\t\t",
    "end.\tnext"
  )

  private def measurer(): (SkiaTextMeasurer, ShapingMemos) =
    val faces     = TestBundledTypefaces.cacheWithInter()
    val stretches = new SkiaShapedTextCache(ligaturesOf = faces.ligaturesOf)
    val memos     = new ShapingMemos()
    (new SkiaTextMeasurer(faces, stretches, memos = memos), memos)

  private def paragraph(seed: Long): String =
    val random = new Random(seed)
    Vector.fill(60)(random.alphanumeric.take(1 + random.nextInt(9)).mkString).mkString(" ").capitalize + "."

  private def printableAscii(seed: Long): String =
    val random = new Random(seed)
    String.valueOf(Array.fill(8 + random.nextInt(40))((' ' + random.nextInt('~' - ' ' + 1)).toChar))

  /** A measurer whose table for `fonts` has been read, or None where the font keeps none. */
  private def warmed(fonts: LineFonts): (SkiaTextMeasurer, Boolean) =
    val (warm, memos) = measurer()
    (1000L to 1060L).foreach(seed => warm.advances(paragraph(seed), 0, paragraph(seed).length, 0, fonts))
    memos.asciiReads.values.forEach(read => scala.util.Try(read.get(30, TimeUnit.SECONDS)): Unit)
    (warm, !memos.asciiTables.isEmpty)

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
    s"$family${if ligatures then " with ligatures" else ""}, once its table is read," should
      "measure every stretch exactly as shaping it does" in {
        val fonts        = LineFonts(FontLoader.logicalSpec(family, 14f).copy(ligatures = ligatures), Vector.empty)
        val (warm, _)    = warmed(fonts)
        val (shaping, _) = measurer()
        val stretches    = Words ++ (1L to 200L).map(printableAscii) ++ Words.map(word => s"lead $word trail")
        val disagreements = stretches.filterNot { stretch =>
          readings(warm.advances(stretch, 0, stretch.length, 0, fonts)) ==
            readings(shaping.advances(stretch, 0, stretch.length, 0, fonts))
        }
        disagreements shouldBe empty
      }
