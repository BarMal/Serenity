package com.serenity.ui.skia

import com.serenity.SkiaPixels
import com.serenity.testkit.TestFonts
import com.serenity.ui.fonts.FontLoader
import org.jetbrains.skia.{Font, Paint, Surface}

/** The comparison of text shaped with our own font runs against Skiko's `TextLine`, for each base font. A `TextLine` is
  * about 5 ms of CPU however short its text, nearly all of what this takes, so the fonts are shared out between two
  * suites that CI's shards run side by side.
  */
private[skia] object FallbackLines:

  /** How many suites the fonts are shared between. */
  val Shares: Int = 2

  /** The fonts of one share, each `Shares`-th from the `share`-th. */
  def share(share: Int): Vector[(String, Font)] =
    namedFonts.zipWithIndex.collect { case (font, index) if index % Shares == share => font }

  val Contexts: Vector[(String, String => String)] = Vector(
    "alone"             -> (c => c),
    "spaces both sides" -> (c => s"  $c  "),
    "letters around"    -> (c => s"ab$c cd"),
    "two in a row"      -> (c => s"$c$c x")
  )

  /** A row with a ligature has more characters than glyphs, so its runs cannot give each character a glyph of its own.
    * General punctuation beside one is laid out by cluster from those runs (#3397); these compare it, with ranges that
    * start or end inside the ligature. Other blocks keep the grapheme route, which `GraphemeRunsSpec` covers.
    */
  val LigatureContexts: Vector[(String, String => String)] = Vector(
    "inside fi ligatures" -> (c => s"fi${c}fi"),
    "inside -> ligatures" -> (c => s"->$c->")
  )

  def contextsFor(cp: Int): Vector[(String, String => String)] =
    if cp >= 0x2000 && cp <= 0x206f then Contexts ++ LigatureContexts else Contexts

  /** The ligature a bundled text face draws in fewer glyphs than characters, on every machine. The bundled code faces
    * draw `->` as a contextual alternate, two glyphs, so beside them that context compares the runs laid out glyph by
    * glyph; an installed face that ligates it (Inter does) compares the cluster route there too.
    */
  val Ligatures: Vector[String] = Vector("fi")

  def text(cp: Int, wrap: String => String): String = wrap(new String(Character.toChars(cp)))

  def baseFonts: Vector[(String, Font)] =
    val config = FontLoader.FontConfig()
    val configured = Vector(
      "text"       -> FontLoader.previewTextSpec(config),
      "code"       -> FontLoader.previewCodeSpec(config),
      "ui"         -> FontLoader.previewUiSpec(config),
      "Serif"      -> TestFonts.serif(12f),
      "SansSerif"  -> TestFonts.sansSerif(12f),
      "Monospaced" -> TestFonts.monospaced(12f)
    ).map((name, font) => s"$name (${font.family})" -> SkiaTypefaces.fontFor(font))
    val bundled = SkiaTypefaces.bundledTypefaces.map(t => s"bundled ${t.getFamilyName}" -> new Font(t, 12f))
    (configured ++ bundled).distinctBy((_, font) =>
      (font.getTypeface.getFamilyName, font.getTypeface.isBold, font.getTypeface.isItalic, font.getSize)
    )

  /** The base fonts by names no two share: a family's faces are told apart by their style, and by number after that. */
  lazy val namedFonts: Vector[(String, Font)] =
    baseFonts
      .map { (name, font) =>
        val style = List("bold" -> font.getTypeface.isBold, "italic" -> font.getTypeface.isItalic).collect {
          case (word, true) => s" $word"
        }
        (name + style.mkString, font)
      }
      .groupBy(_._1)
      .values
      .flatMap {
        case Vector(only) => Vector(only)
        case faces        => faces.zipWithIndex.map { case ((name, font), index) => (s"$name (${index + 1})", font) }
      }
      .toVector
      .sortBy(_._1)

  /** The pixels `[from, until)` of a stretch leaves on `surface`, which is wiped first. */
  private def pixels(surface: Surface, paint: Paint, stretch: SkiaShapedStretch, from: Int, until: Int): Array[Int] =
    val canvas = surface.getCanvas
    val _      = canvas.clear(0xffffffff)
    stretch.draw(canvas, from, until, 12f, 30f, paint)
    SkiaPixels.read(surface)

  private def ranges(length: Int): Vector[(Int, Int)] =
    (Vector((0, length)) ++ (0 until length).map(i => (i, i + 1)) ++ Vector((1, length - 1)))
      .filter((a, b) => a < b)
      .distinct

  private def differences(
    surface: Surface,
    paint: Paint,
    routed: SkiaShapedStretch,
    reference: SkiaShapedStretch,
    length: Int
  ): Vector[String] =
    val edges =
      (-1 to length + 1).filter(i => routed.leftEdgeOf(i) != reference.leftEdgeOf(i)).map(i => s"leftEdgeOf($i)")
    val draws =
      ranges(length)
        .filter((a, b) =>
          !java.util.Arrays.equals(pixels(surface, paint, routed, a, b), pixels(surface, paint, reference, a, b))
        )
        .map((a, b) => s"pixels[$a,$b)")
    (edges ++ draws).toVector

  /** One routed and one reference cache for the whole font: each owns a native `Shaper` that is never closed, and a
    * cache per string left tens of thousands of them to the garbage collector, which a mostly idle heap does not run.
    */
  def differencesOn(fontName: String, font: Font): Vector[String] =
    val routedCache    = new SkiaShapedTextCache()
    val referenceCache = new SkiaShapedTextCache()
    onSurface { (surface, paint) =>
      for
        cp              <- FallbackRuns.checkedCodePoints
        (context, wrap) <- contextsFor(cp)
        string = text(cp, wrap)
        found <-
          val routed    = routedCache.stretchOf(string, ShapingFont(font, ligatures = true))
          val reference = referenceCache.shapeLine(string, ShapingFont(font, ligatures = true))
          differences(surface, paint, routed, reference, string.length)
            .map(what => f"$fontName / U+$cp%04X / $context: $what")
      yield found
    }

  /** One pair of stretches compared on a surface of its own. */
  def differences(routed: SkiaShapedStretch, reference: SkiaShapedStretch, length: Int): Vector[String] =
    onSurface(differences(_, _, routed, reference, length))

  /** A surface is one worker's own: it is not safe to draw on from two threads. */
  private def onSurface[A](use: (Surface, Paint) => A): A =
    val surface = Surface.Companion.makeRasterN32Premul(260, 44)
    val paint   = new Paint()
    try
      paint.setColor(0xff000000)
      use(surface, paint)
    finally
      paint.close()
      surface.close()

  /** The differences grouped by font and context, with the code points, so a CI log shows the pattern at a glance. */
  def summary(failures: Vector[String]): String =
    val grouped = failures
      .flatMap { line =>
        val parts = line.split(" / ", 3)
        if parts.length == 3 then Some((parts(0), parts(1), parts(2).takeWhile(_ != ':'))) else None
      }
      .groupBy((font, _, context) => (font, context))
    grouped.toVector
      .sortBy(_._1)
      .map {
        case ((font, context), items) =>
          val codePoints = items.map(_._2).distinct.sorted
          s"FALLBACK-RUNS DIFFERENCES [$font / $context]: ${codePoints.size} code points: ${codePoints.take(40).mkString(" ")}"
      }
      .mkString("\n")
