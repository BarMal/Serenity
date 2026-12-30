package com.serenity.ui.skia

import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicReference

import scala.util.Random

import com.serenity.SkiaPixels
import org.jetbrains.skia.shaper.{RunHandler, RunInfo, Shaper}
import org.jetbrains.skia.{Font, FontMgr, Paint, Point, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Left-to-right text of any script is shaped in our own runs, as Skiko's `TextLine` costs 5 to 8 ms a call. `TextLine`
  * is the reference: the glyphs land where it puts them and draw the same pixels.
  */
final class GraphemeRunsSpec extends AnyFlatSpec with Matchers:

  private val Words = Vector(
    "Russian"    -> "Привет, мир 12",
    "Greek"      -> "Ελληνικά κείμενο",
    "Korean"     -> "한국어 문장, abc",
    "Thai"       -> "สวัสดีครับ น้ำ",
    "Hindi"      -> "नमस्ते हिन्दी",
    "Tamil"      -> "தமிழ் கொ",
    "Bengali"    -> "বাংলা কো",
    "Georgian"   -> "ქართული",
    "Armenian"   -> "Հայերեն",
    "Vietnamese" -> "Tie\u0302\u0301ng Vie\u0323\u0302t",
    "emoji"      -> "hi \ud83d\ude42 x",
    "skin tone"  -> "\ud83d\udc4d\ud83c\udffd ok",
    "flag"       -> "\ud83c\uddec\ud83c\udde7 x",
    "rare kanji" -> "\ud842\udfb7\u91ce\u5bb6",
    "mixed"      -> "abc Привет 한국 \ud83d\ude42 end",
    "indented"   -> "\tПривет\t한국",
    "family"     -> "a \ud83d\udc69\u200d\ud83d\udc67 b",
    "heart"      -> "\u2764\ufe0f and \u2764\ufe0e",
    "keycap"     -> "1\ufe0f\u20e3 x",
    "rainbow"    -> "\ud83c\udff3\ufe0f\u200d\ud83c\udf08",
    "isolate"    -> "Привет \u2066b\u2069, ok"
  )

  private def characters(ranges: Range*): Vector[String] =
    ranges.toVector.flatten.filter(Character.isDefined).map(Character.toString)

  private val Tab = Vector("\t")

  private val Alphabets: Vector[Vector[String]] = Vector(
    characters(0x20 to 0x7e, 0xa1 to 0xac, 0xae to 0x24f),
    characters(0x300 to 0x34e, 0x350 to 0x36f),
    characters(0x370 to 0x3ff, 0x1f00 to 0x1fff),
    characters(0x400 to 0x52f),
    characters(0x531 to 0x58a),
    characters(0x900 to 0x97f),
    characters(0x980 to 0x9fe),
    characters(0xb80 to 0xbff),
    characters(0xe01 to 0xe5b),
    characters(0xe81 to 0xedf),
    characters(0x1000 to 0x109f),
    characters(0x10a0 to 0x10ff),
    characters(0x1100 to 0x115e, 0x1161 to 0x11ff),
    characters(0x1200 to 0x137c),
    characters(0x1780 to 0x17b3, 0x17b6 to 0x17dd),
    characters(0x2010 to 0x2027, 0x2190 to 0x22ff),
    characters(0x3041 to 0x30ff, 0x4e00 to 0x9fff by 101),
    characters(0xac00 to 0xd7a3 by 37),
    characters(0x1d400 to 0x1d7ff by 7),
    characters(0x1f1e6 to 0x1f1ff, 0x1f3fb to 0x1f3ff, 0x1f600 to 0x1f64f, 0x2600 to 0x26ff),
    characters(
      0xad to 0xad,
      0x200b to 0x200d,
      0x2060 to 0x2060,
      0x2066 to 0x2066,
      0x2068 to 0x2069,
      0x20e3 to 0x20e3,
      0xfe0e to 0xfe0f,
      0xfeff to 0xfeff,
      0x1f466 to 0x1f469,
      0x2764 to 0x2764,
      0x30 to 0x32
    ),
    Tab
  )

  /** Every alphabet alone, then mixtures of up to three, the same on every run. */
  private def samples(count: Int): Vector[String] =
    val random                          = new Random(7)
    def oneOf[A](choices: Vector[A]): A = choices(random.nextInt(choices.size))
    def text(alphabets: Vector[Vector[String]]): String =
      Vector.fill(1 + random.nextInt(9))(oneOf(oneOf(alphabets))).mkString
    Alphabets.flatMap(alphabet => Vector.fill(4)(text(Vector(alphabet)))) ++
      Vector.fill(count)(text(Vector.fill(1 + random.nextInt(3))(oneOf(Alphabets))))

  private def baseFonts: Vector[(String, Font)] =
    val bundled = SkiaTypefaces.bundledTypefaces.filterNot(face => face.isBold || face.isItalic)
    val installed = Vector("DejaVu Sans", "DejaVu Serif", "Liberation Serif", "Segoe UI", "Helvetica").flatMap { family =>
      Option(FontMgr.Companion.getDefault().matchFamily(family)).filter(_.count() > 0).map(_.getTypeface(0))
    }
    (bundled ++ installed).toVector.map(face => face.getFamilyName -> new Font(face, 12f))

  private def base: ShapingFont =
    baseFonts.headOption.map((_, font) => ShapingFont(font, ligatures = true)).getOrElse(fail("no bundled font"))

  private val SurfaceWidth = 420

  private def pixels(stretch: SkiaShapedStretch, from: Int, until: Int): Array[Int] =
    val surface = Surface.Companion.makeRasterN32Premul(SurfaceWidth, 60)
    val paint   = new Paint()
    try
      val _ = surface.getCanvas.clear(0xffffffff)
      paint.setColor(0xff000000)
      stretch.draw(surface.getCanvas, from, until, 12f, 35f, paint)
      SkiaPixels.read(surface)
    finally
      paint.close()
      surface.close()

  private def graphemesOf(text: String, font: Font): Option[Array[Int]] =
    GraphemeRuns.of(text, font, FallbackFonts.system).map(_.boundaries)

  private def described(text: String): String =
    text.codePoints().toArray.map(codePoint => f"U+$codePoint%04X").mkString(" ")

  private def lightness(argb: Int): Int = argb & 0xff

  /** Text between tabs used to be cut off at them, so there the new drawing may only have more ink. */
  private def drawsAlike(text: String, routed: Array[Int], reference: Array[Int]): Boolean =
    if text.contains('\t') then routed.indices.forall(at => lightness(routed(at)) <= lightness(reference(at)))
    else java.util.Arrays.equals(routed, reference)

  /** Each pixel two drawings disagree on, and by how much lighter the first is. */
  private def pixelsApart(routed: Array[Int], reference: Array[Int]): String =
    routed.indices
      .filter(at => routed(at) != reference(at))
      .map(at => s"${at % SurfaceWidth},${at / SurfaceWidth}:${lightness(routed(at)) - lightness(reference(at))}")
      .mkString(" ")

  /** One glyph as it is drawn: whose it is, which, and where. A blank one, as an invisible character such as a soft
    * hyphen has, is only where it is: whose blank it is depends on the font of the text beside it, and draws nothing.
    */
  final private case class Placed(ink: Option[(String, Int)], x: Float, y: Float)

  private def placed(font: Font, glyph: Short, x: Float, y: Float): Placed =
    val paint = new Paint()
    val blank =
      try font.getBounds(Array(glyph), paint).forall(_.isEmpty)
      finally paint.close()
    Placed(Option.unless(blank)(nameOf(font) -> (glyph & 0xffff)), x, y)

  private def nameOf(font: Font): String =
    val face = font.getTypeface
    s"${face.getFamilyName}${if face.isBold then " bold" else ""}${if face.isItalic then " italic" else ""}"

  private def placedBy(stretch: ClusterStretch): Vector[Placed] =
    val drawn = stretch.glyphs
    drawn.glyphs.indices.toVector.map { at =>
      val font = stretch.fontRuns
        .find((end, _) => drawn.clusters(at) < end)
        .map((_, font) => font)
        .getOrElse(fail(s"no font for glyph $at"))
      placed(font, drawn.glyphs(at), drawn.xs(at), drawn.yOf(at))
    }

  /** What Skia's shaper places with the font, script and bidi runs `TextLine` is made with; the line itself hands out
    * its glyphs and positions but not their fonts.
    */
  private def placedBySkia(text: String, font: Font): Vector[Placed] =
    val line = AtomicReference(Vector.empty[Placed])
    val penX = AtomicReference(0f)
    val handler = new RunHandler:
      def beginLine(): Unit               = ()
      def runInfo(info: RunInfo): Unit    = ()
      def commitRunInfo(): Unit           = ()
      def commitLine(): Unit              = ()
      def runOffset(info: RunInfo): Point = Point(penX.get, 0f)
      def commitRun(info: RunInfo, glyphs: Array[Short], positions: Array[Point], clusters: Array[Int]): Unit =
        val run = glyphs.zip(positions).map((glyph, at) => placed(info.getFont, glyph, at.getX, at.getY))
        line.updateAndGet(_ ++ run): Unit
        penX.updateAndGet(_ + info.getAdvanceX): Unit
    val shaper = Shaper.Companion.make()
    try shaper.shape(text, font, ShapingFont(font, ligatures = true).options, Float.MaxValue, handler): Unit
    finally shaper.close()
    line.get

  private def routedTexts: Vector[(String, Font, String, ClusterStretch)] =
    for
      (name, font) <- baseFonts
      routed = new SkiaShapedTextCache()
      text <- samples(150) ++ Words.map(_._2)
      stretch <- Vector(routed.stretchOf(text, ShapingFont(font, ligatures = true))).collect {
        case c: ClusterStretch => c
      }
    yield (name, font, text, stretch)

  "Text shaped in grapheme runs" should "place the glyphs Skia places, from the same fonts" in {
    // Skia sends a tab to a fallback font, which the runs do not (#3123), so text with one is held to its edges below.
    val compared = routedTexts.filterNot((_, _, text, _) => text.contains('\t'))
    val apart = compared.flatMap { (name, font, text, stretch) =>
      val (mine, skia) = (placedBy(stretch), placedBySkia(text, font))
      Option.when(mine != skia)(s"$name / ${described(text)}: $mine, but Skia has $skia")
    }

    compared should not be empty
    withClue(s"${apart.size} of ${compared.size} apart, first: ${apart.take(5).mkString("; ")}\n")(apart shouldBe empty)
  }

  it should "end each character where TextLine does" in {
    val apart =
      for
        (name, font, text, stretch) <- routedTexts
        reference = referenceFor(text, font)
        at <- graphemesOf(text, font).flatMap(_.find(at => stretch.leftEdgeOf(at) != reference.leftEdgeOf(at)))
      yield s"$name / ${described(text)}: edge $at"

    withClue(s"${apart.size} apart, first: ${apart.take(15).mkString("; ")}\n")(apart shouldBe empty)
  }

  it should "draw the pixels TextLine draws, whatever scripts are mixed" in {
    val found =
      for
        (name, font, text, stretch) <- routedTexts
        if !(onWindows && VariesOnWindows.contains(described(text)))
        reference = referenceFor(text, font)
        boundaries <- graphemesOf(text, font).toVector
        from       <- List(0, boundaries(1)).distinct.filter(_ < text.length)
        (drawn, expected) = (pixels(stretch, from, text.length), pixels(reference, from, text.length))
        if !drawsAlike(text, drawn, expected)
      yield s"$name / ${described(text)}: pixels from $from: ${pixelsApart(drawn, expected)}"

    withClue(s"${found.size} differences, first: ${found.take(15).mkString("; ")}\n") {
      found shouldBe (if onWindows then knownOnWindows else Vector.empty)
    }
  }

  private def referenceFor(text: String, font: Font): SkiaShapedStretch =
    val shaping = ShapingFont(font, ligatures = true)
    val cache   = new SkiaShapedTextCache()
    if text.contains('\t') then cache.shapeTabbedLine(text, shaping) else cache.shapeLine(text, shaping)

  private val onWindows: Boolean = System.getProperty("os.name", "").toLowerCase.contains("windows")

  /** Text Windows does not draw the same way every time: CI run 52703960859 had a pixel of it apart, where runs
    * 52706285571 and 52708366983, of the same commit, had none.
    */
  private val VariesOnWindows = Set("U+1FEE U+0391 U+1F6F U+1F32 U+03B4 U+1FAA")

  /** On Windows a few pixels differ, the same ones each time, though every glyph is the same and in the same place. */
  private def knownOnWindows: Vector[String] =
    val resource = "/text-measure/grapheme-pixels-windows.tsv"
    val stream   = Option(getClass.getResourceAsStream(resource)).getOrElse(fail(s"no $resource on the classpath"))
    val text =
      try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
      finally stream.close()
    text.linesIterator.filterNot(line => line.isEmpty || line.startsWith("#")).toVector

  it should "not go through TextLine for ordinary words, in any script an installed font has" in {
    val shaping = base
    val used = Words.filter((_, text) => graphemesOf(text, shaping.font).isDefined).filter { (_, text) =>
      val cache = new SkiaShapedTextCache()
      val _     = cache.stretchOf(text, shaping)
      cache.lineShapings != 0L
    }
    used.map(_._1) shouldBe empty
    graphemesOf("Привет", shaping.font) should not be empty
  }

  it should "keep a character inside a grapheme at the grapheme's own edge, at the end of the text too" in {
    val stretch = new SkiaShapedTextCache().stretchOf("ae\u0301 e\u0301", base)

    stretch.leftEdgeOf(2) shouldBe stretch.leftEdgeOf(1)
    stretch.leftEdgeOf(5) shouldBe stretch.leftEdgeOf(4)
    stretch.leftEdgeOf(6).zip(stretch.leftEdgeOf(4)).exists(_ > _) shouldBe true
    stretch.leftEdgeOf(-1) shouldBe None
    stretch.leftEdgeOf(7) shouldBe None
  }

  it should "say where its ink is" in {
    val shaping = base
    val word    = "Привет"
    val stretch = new SkiaShapedTextCache().stretchOf(word, shaping)
    val inkOf   = (font: Font) => InkTable.glyphs(font)

    val tally = GlyphTally.standalone()
    stretch.addInk(0, word.length, inkOf, tally)

    val (top, bottom) = tally.span.getOrElse(fail("the ink was not placed"))
    top should be < -5f
    bottom should be >= 0f
  }

  it should "not go through TextLine for joined emoji, variants and keycaps in the emoji font" in {
    val emojiFont = SkiaTypefaces.bundledTypefaces
      .find(_.getFamilyName == "Noto Emoji")
      .map(face => ShapingFont(new Font(face, 12f), ligatures = true))
      .getOrElse(fail("the bundled Noto Emoji is missing"))
    List("\ud83d\udc69\u200d\ud83d\udc67", "\u2764\ufe0f", "\ud83c\udff3\ufe0f\u200d\ud83c\udf08", "1\ufe0f\u20e3")
      .foreach { text =>
        withClue(described(text)) {
          val cache = new SkiaShapedTextCache()
          val _     = cache.stretchOf(text, emojiFont)
          cache.lineShapings shouldBe 0L
        }
      }
  }

  it should "leave to TextLine a grapheme no one font has, a mark on a tab, and a part that reads right to left" in {
    val noFallback = FallbackFonts.matching((_, _) => None)
    val texts = Vector(
      "joined emoji"  -> "\ud83d\udc69\u200d\ud83d\udc67 x",
      "mark on a tab" -> "П\t\u0301x",
      "right to left" -> "П \u2067b\u2069"
    )
    texts.foreach { (label, text) =>
      withClue(label)(GraphemeRuns.of(text, base.font, noFallback).isDefined shouldBe false)
    }
    val cache = new SkiaShapedTextCache(fallbacks = noFallback)
    val _     = cache.stretchOf("\ud83d\udc69\u200d\ud83d\udc67 x", base)
    cache.lineShapings shouldBe 1L
  }
