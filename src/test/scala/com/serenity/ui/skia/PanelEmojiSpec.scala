package com.serenity.ui.skia

import com.serenity.SkiaPixels
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.TextMeasurer.LineFonts
import org.jetbrains.skia.{Font, Paint, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Text no layout has cut into fonts, as a panel's is: its emoji come from the bundled emoji face, as a document's do,
  * and not from whichever installed font has the first character of one.
  */
class PanelEmojiSpec extends AnyFlatSpec with Matchers:

  private val joined = List(
    "a family"           -> "\ud83d\udc68\u200d\ud83d\udc69\u200d\ud83d\udc67",
    "a rainbow flag"     -> "\ud83c\udff3\ufe0f\u200d\ud83c\udf08",
    "a skin tone"        -> "\ud83d\udc69\ud83c\udffd\u200d\ud83d\udcbb",
    "a heart"            -> "\u2764\ufe0f",
    "a keycap"           -> "1\ufe0f\u20e3",
    "a national flag"    -> "\ud83c\uddec\ud83c\udde7",
    "an emoji by itself" -> "\ud83d\ude42"
  )

  private val sentences =
    List("Latin" -> ("find ", " here"), "Hebrew" -> ("שלום ", " עולם"), "Arabic" -> ("مرحبا ", " abc"))

  private val spec = TestFontSpecs.logical("SansSerif", 12f)

  private def base: ShapingFont = ShapingFont(SkiaTypefaces.fontFor(spec), ligatures = false)

  private def bundledEmoji: Font =
    BundledFaces.default
      .faceOf("Noto Emoji", bold = false, italic = false)
      .map(FallbackFonts.derived(base.font, _))
      .getOrElse(fail("no bundled emoji face"))

  private def pixels(stretch: SkiaShapedStretch, from: Int, until: Int, x: Float): Vector[Int] =
    val surface = Surface.Companion.makeRasterN32Premul(200, 40)
    val paint   = new Paint()
    try
      val _ = surface.getCanvas.clear(0xffffffff)
      paint.setColor(0xff000000)
      stretch.draw(surface.getCanvas, from, until, x, 25f, paint)
      SkiaPixels.read(surface).toVector
    finally
      paint.close()
      surface.close()

  private def endOf(text: String): Float =
    TestMeasure.measurer.exactCaretsAndEdges(text, 0, LineFonts(spec, Vector.empty))._1.last

  for
    (script, (before, after)) <- sentences
    (label, emoji)            <- joined
  do
    s"$label in $script panel text" should "be one glyph of the bundled emoji face, and not go through TextLine" in {
      val text    = before + emoji + after
      val cache   = new SkiaShapedTextCache()
      val stretch = cache.stretchOf(text, base)

      cache.lineShapings shouldBe 0L
      val alone = new SkiaShapedTextCache().stretchOf(emoji, ShapingFont(bundledEmoji, ligatures = false))
      val drawn = pixels(stretch, before.length, before.length + emoji.length, 5f)
      drawn.count(_ != 0xffffffff) should be > 20
      drawn.zip(pixels(alone, 0, emoji.length, 5f)).count(_ != _) shouldBe 0

      val width = alone.leftEdgeOf(emoji.length).getOrElse(fail("no width"))
      width should be <= 16f
      endOf(text) shouldBe (endOf(before + after) + width) +- 1f
    }

  "An emoji beside a character no font has" should "still be the bundled face's" in {
    val noFonts = FallbackFonts.matching((_, _) => None).withBundledEmoji
    val cache   = new SkiaShapedTextCache(fallbacks = noFonts)
    val family  = joined.headOption.fold(fail("no emoji"))(_._2)
    val stretch = cache.stretchOf(s"$family \u4e2d", base)
    val alone   = new SkiaShapedTextCache().stretchOf(family, ShapingFont(bundledEmoji, ligatures = false))

    cache.lineShapings shouldBe 0L
    pixels(stretch, 0, family.length, 5f).zip(pixels(alone, 0, family.length, 5f)).count(_ != _) shouldBe 0
    pixels(stretch, family.length + 1, family.length + 2, 5f).count(_ != 0xffffffff) should be > 0
  }

  "A symbol that is text unless it asks to be an emoji" should "stay in the font it had" in {
    val snowman = "a \u2603"
    val stretch = new SkiaShapedTextCache().stretchOf(snowman, base)
    val before  = new SkiaShapedTextCache(fallbacks = FallbackFonts.system).stretchOf(snowman, base)
    pixels(stretch, 0, snowman.length, 5f).zip(pixels(before, 0, snowman.length, 5f)).count(_ != _) shouldBe 0
  }
