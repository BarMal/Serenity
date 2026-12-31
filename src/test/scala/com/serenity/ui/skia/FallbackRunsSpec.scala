package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicInteger

import org.jetbrains.skia.{Font, Typeface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Text with characters the base font lacks is shaped by supplying our own font runs instead of Skiko's `TextLine`,
  * which costs 4 to 8 ms a call whatever the text. `FallbackLinesSpec` compares it with `TextLine` itself, for the code
  * points of `FallbackRuns.checkedCodePoints` (every one of the allowlist but the ideographs, of which a fixed sample),
  * so the two cannot drift apart unnoticed.
  */
final class FallbackRunsSpec extends AnyFlatSpec with Matchers:

  import FallbackLines.{Contexts, baseFonts, differences, text}

  /** The ranges the owner approved, before the controls are taken out. */
  private val ApprovedRanges =
    Vector(0x2500 to 0x257f, 0x2190 to 0x21ff, 0x2000 to 0x206f, 0x3000 to 0x30ff, 0x4e00 to 0x9fff, 0xff00 to 0xffef)

  /** Bidi and joiner controls, and the line and paragraph separators, which differed from `TextLine` on macOS. */
  private val Controls: Set[Int] =
    Set(0x200c, 0x200d, 0x200e, 0x200f, 0x2028, 0x2029) ++ (0x202a to 0x202e) ++ (0x2066 to 0x2069)

  /** Marks that combine with the character before them, which `TextLine` shapes with it: the ideographic tone marks,
    * the kana voiced sound marks and their halfwidth forms.
    */
  private val Combining: Set[Int] =
    (0x302a to 0x302f).toSet ++ Set(0x3099, 0x309a, 0xff9e, 0xff9f)

  private val Witnesses = Vector(0x2502, 0x2192, 0x2014)

  /** A base font without a box-drawing glyph on every machine: the bundled Monaspace Neon, whose file is the same
    * everywhere, unlike the system fonts, one of which may well have the glyph.
    */
  private def lacking: Font =
    SkiaTypefaces.bundledTypefaces
      .find(t => t.getFamilyName == "Monaspace Neon" && !t.isBold)
      .map(new Font(_, 12f))
      .getOrElse(fail("the bundled Monaspace Neon is missing"))

  "The allowlist" should "be the approved ranges without the bidi and joiner controls, the separators and undefined code points" in {
    val approved =
      ApprovedRanges.flatten.filterNot(Controls).filterNot(Combining).filter(Character.isDefined)
    val listed = ApprovedRanges.flatten.filter(FallbackRuns.isAllowlisted)

    listed shouldBe approved
    Controls.exists(FallbackRuns.isAllowlisted) shouldBe false
    FallbackRuns.isAllowlisted(0x2065) shouldBe false
    FallbackRuns.isAllowlisted('a'.toInt) shouldBe false
    FallbackRuns.isAllowlisted(0x2fff) shouldBe false
  }

  "The checked code points" should "be every allowlisted one but the ideographs, and of those the edges, the stride and the common ones" in {
    val checked    = FallbackRuns.checkedCodePoints.toSet
    val ideographs = 0x4e00 to 0x9fff
    FallbackRuns.codePoints.filterNot(ideographs.contains).forall(checked) shouldBe true
    checked(0x4e00) shouldBe true
    checked(0x9fff) shouldBe true
    ideographs.by(FallbackRuns.IdeographStride).filter(FallbackRuns.isAllowlisted).forall(checked) shouldBe true
    "的一是不了人我在有他".codePoints().toArray.forall(checked) shouldBe true
    FallbackRuns.IdeographStride shouldBe 61
    checked.count(ideographs.contains) should be < 500
  }

  "The shares the fonts are compared in" should "be every base font between them, each once" in {
    val shared = (0 until FallbackLines.Shares).flatMap(FallbackLines.share).map(_._1)

    shared.distinct shouldBe shared
    shared.toSet shouldBe FallbackLines.namedFonts.map(_._1).toSet
    FallbackLines.namedFonts should have size FallbackLines.baseFonts.size
  }

  "Text shaped with our own runs" should "not use TextLine for the cold frame's box bar, or any witness, wherever a font has the characters" in {
    val used = for
      (fontName, font) <- baseFonts :+ ("bundled Monaspace Neon" -> lacking)
      cp               <- Witnesses
      (context, wrap)  <- Contexts
      string = text(cp, wrap)
      if FallbackRuns.runsFor(string, font, FallbackFonts.system).isDefined
      cache = new SkiaShapedTextCache()
      _     = cache.stretchOf(string, ShapingFont(font, ligatures = true))
      if cache.lineShapings != 0L
    yield f"$fontName / U+$cp%04X / $context"

    withClue(s"TextLine still used for: ${used.take(10).mkString("; ")}\n") {
      used shouldBe empty
    }
  }

  it should "not use TextLine for the box bar on a base font that lacks it, when any installed font has it" in {
    val font = lacking
    font.getTypeface.getUTF32Glyph(0x2502) shouldBe 0
    val installed = FallbackFonts.system.typefaceFor(font.getTypeface, 0x2502).exists(_.getUTF32Glyph(0x2502) != 0)
    assume(installed, "no installed font has U+2502 on this machine")

    val cache = new SkiaShapedTextCache()
    cache.stretchOf("  \u2502  ", ShapingFont(font, ligatures = true))

    cache.lineShapings shouldBe 0L
  }

  it should "leave joiners, isolates and variants to TextLine when no font is found for them" in {
    val outside = Vector(
      "joiner in a row"    -> "a‍b",
      "bidi isolate"       -> "a⁦b⁩",
      "emoji with variant" -> "❤️ x"
    )
    val font = lacking
    outside.foreach { (label, string) =>
      withClue(label) {
        val cache = new SkiaShapedTextCache(fallbacks = FallbackFonts.matching((_, _) => None))
        cache.stretchOf(string, ShapingFont(font, ligatures = true))
        cache.lineShapings shouldBe 1L
      }
    }
  }

  it should "shape right-to-left text in bidi runs, not through TextLine" in {
    val font = lacking
    List("Arabic" -> "ال x", "Hebrew" -> "\u05e9\u05dc\u05d5\u05dd x").foreach { (label, string) =>
      withClue(label) {
        val cache  = new SkiaShapedTextCache()
        val shaped = cache.stretchOf(string, ShapingFont(font, ligatures = true))

        cache.lineShapings shouldBe 0L
        shaped.leftEdgeOf(0) should not be empty
      }
    }
  }

  it should "fall back to TextLine, with the same result, when the character-match call is unavailable" in {
    val font   = lacking
    val string = "  │  "
    val cache  = new SkiaShapedTextCache(fallbacks = FallbackFonts.unavailable)

    val routed = cache.stretchOf(string, ShapingFont(font, ligatures = true))

    cache.lineShapings shouldBe 1L
    differences(
      routed,
      new SkiaShapedTextCache().shapeLine(string, ShapingFont(font, ligatures = true)),
      string.length
    ) shouldBe empty
  }

  it should "fall back to TextLine when no installed font has the character" in {
    val font   = lacking
    val string = "  │  "
    val cache  = new SkiaShapedTextCache(fallbacks = FallbackFonts.matching((_, _) => None))

    cache.stretchOf(string, ShapingFont(font, ligatures = true))

    cache.lineShapings shouldBe 1L
  }

  it should "ask the font manager once for a character and base font, however often the character is shaped" in {
    val font  = lacking
    val asked = new AtomicInteger(0)
    val cache = new SkiaShapedTextCache(fallbacks = FallbackFonts.matching { (base, cp) =>
      val _ = asked.incrementAndGet()
      FallbackFonts.system.typefaceFor(base, cp)
    })

    List("│", "a│b", "  │  ", "││").foreach(string => cache.stretchOf(string, ShapingFont(font, ligatures = true)))

    asked.get shouldBe 1
    cache.lineShapings shouldBe 0L
  }

  it should "give a typeface for a character the base font lacks, from the system's font manager" in {
    val font                    = lacking
    val found: Option[Typeface] = FallbackFonts.system.typefaceFor(font.getTypeface, 0x2502)

    found.map(_.getUTF32Glyph(0x2502)).exists(_ != 0) shouldBe true
  }
