package com.serenity.ui.skia

import java.awt.Font
import java.awt.font.TextAttribute
import java.util.concurrent.atomic.AtomicInteger

import com.serenity.testkit.AwtFonts
import com.serenity.ui.renderer.FontSpec
import org.jetbrains.skia.Typeface
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class SkiaFontCacheSpec extends AnyFlatSpec with Matchers:

  final private class CountingResolver:
    val calls = new AtomicInteger(0)

    def apply(key: SkiaTypefaces.TypefaceKey): Typeface =
      val _ = calls.incrementAndGet()
      SkiaTypefaces.typefaceFor(key)

  private def serif(style: Int, size: Int): Font = new Font(Font.SERIF, style, size)

  /** A different font to AWT that measures every string the same, so it chooses its face from the same inputs. */
  private def struckThrough(font: Font): Font =
    font.deriveFont(java.util.Map.of(TextAttribute.STRIKETHROUGH, TextAttribute.STRIKETHROUGH_ON))

  "SkiaFontCache" should "give two AWT fonts that describe the same spec one face" in {
    val cache  = new SkiaFontCache()
    val first  = AwtFonts.spec(serif(Font.PLAIN, 14))
    val second = AwtFonts.spec(serif(Font.PLAIN, 14).deriveFont(14.0f))
    (cache.faceFor(first) eq cache.faceFor(second)) shouldBe true
    cache.size shouldBe 1
  }

  it should "choose a face from the family and style alone, so a spec made from data and one read from AWT share it" in {
    val resolver = new CountingResolver
    val cache    = new SkiaFontCache(resolveTypeface = resolver(_))
    val data     = FontSpec(Font.SERIF, "Serif", 14f, false, false, false, false)
    val read     = AwtFonts.spec(serif(Font.PLAIN, 14))

    cache.faceFor(data).font.getTypeface.getUniqueId shouldBe cache.faceFor(read).font.getTypeface.getUniqueId
    resolver.calls.get shouldBe 1
  }

  it should "look a typeface up once for fonts that choose their face from the same inputs" in {
    val resolver = new CountingResolver
    val cache    = new SkiaFontCache(resolveTypeface = resolver(_))
    val plain    = serif(Font.PLAIN, 14)
    val struck   = struckThrough(plain)
    struck should not be plain

    cache.faceFor(AwtFonts.spec(plain))
    cache.faceFor(AwtFonts.spec(struck))

    resolver.calls.get shouldBe 1
    cache.size shouldBe 2
  }

  it should "look a typeface up once for a family and style however many sizes it is used at" in {
    val resolver = new CountingResolver
    val cache    = new SkiaFontCache(resolveTypeface = resolver(_))

    val faces = List(14, 16, 18).map(size => cache.faceFor(AwtFonts.spec(serif(Font.PLAIN, size))))

    resolver.calls.get shouldBe 1
    faces.map(_.font.getSize) shouldBe List(14.0f, 16.0f, 18.0f)
    faces.map(_.font.getTypeface.getUniqueId).distinct should have size 1
  }

  private val monospaced   = FontSpec(Font.MONOSPACED, "Monospaced", 14f, false, false, false, false)
  private val proportional = FontSpec(Font.SERIF, "Serif", 14f, false, false, false, false)

  it should "measure a font's cell once, however often layout asks for it" in {
    val cache = new SkiaFontCache()

    cache.cellMetrics(monospaced) should be theSameInstanceAs cache.cellMetrics(monospaced)
  }

  it should "measure again for a spec that differs in anything the cell depends on" in {
    val cache = new SkiaFontCache()
    val kept  = cache.cellMetrics(monospaced)
    val specs = List(
      monospaced.copy(sizePt = 28f),
      monospaced.copy(bold = true),
      monospaced.copy(italic = true),
      proportional
    )

    specs.foreach(spec => withClue(s"$spec: ")(cache.cellMetrics(spec) shouldBe new SkiaFontCache().cellMetrics(spec)))
    cache.cellMetrics(monospaced.copy(sizePt = 28f)).lineHeight should be > kept.lineHeight
    cache.cellMetrics(monospaced) should be theSameInstanceAs kept
  }

  it should "forget a font's cell with its face" in {
    val cache = new SkiaFontCache(maxFaces = 1)
    val kept  = cache.cellMetrics(monospaced)
    val _     = cache.cellMetrics(proportional)

    cache.cellMetrics(monospaced) shouldBe kept
    cache.cellMetrics(monospaced) shouldNot be theSameInstanceAs kept
  }

  it should "say of each face whether its letters are one width and whether they keep to its cell" in {
    val cache    = new SkiaFontCache()
    val measurer = new SkiaTextMeasurer(cache)

    cache.faceFor(monospaced).monospaced shouldBe true
    cache.faceFor(proportional).monospaced shouldBe false
    List(monospaced, monospaced.copy(sizePt = 13.3f), proportional).foreach { spec =>
      val face = cache.faceFor(spec)
      withClue(s"$spec: ") {
        measurer.isMonospaced(spec) shouldBe face.monospaced
        measurer.measuresProportionally(spec) shouldBe (!face.monospaced || spec.ligatures || face.driftsFromCell)
      }
    }
  }

  it should "look a typeface up for each style of a family" in {
    val resolver = new CountingResolver
    val cache    = new SkiaFontCache(resolveTypeface = resolver(_))

    List(Font.PLAIN, Font.BOLD, Font.ITALIC, Font.BOLD | Font.ITALIC).foreach(style =>
      cache.faceFor(AwtFonts.spec(serif(style, 14)))
    )

    resolver.calls.get shouldBe 4
  }

  it should "build the same Skia font from a remembered typeface as from a fresh lookup" in {
    val cache  = new SkiaFontCache()
    val plain  = serif(Font.PLAIN, 14)
    val struck = struckThrough(plain)

    cache.faceFor(AwtFonts.spec(plain))
    val remembered = cache.faceFor(AwtFonts.spec(struck)).font
    val fresh      = SkiaTypefaces.fontFor(AwtFonts.spec(struck))

    remembered.getTypeface.getUniqueId shouldBe fresh.getTypeface.getUniqueId
    remembered.getSize shouldBe fresh.getSize
    remembered.getSkewX shouldBe fresh.getSkewX
    remembered.isEmboldened shouldBe fresh.isEmboldened
    remembered.measureTextWidth("Hoxi AVATAR fi To") shouldBe fresh.measureTextWidth("Hoxi AVATAR fi To")
  }

  it should "forget remembered typefaces with the faces it drops" in {
    val resolver = new CountingResolver
    val cache    = new SkiaFontCache(maxFaces = 1, resolveTypeface = resolver(_))
    val first    = serif(Font.PLAIN, 14)

    cache.faceFor(AwtFonts.spec(first))
    cache.faceFor(AwtFonts.spec(serif(Font.PLAIN, 16)))
    cache.faceFor(AwtFonts.spec(first))

    resolver.calls.get shouldBe 3
  }

  // Skiko hashes a font by its native address, and a fallback font is made anew for each line shaped with one.
  it should "measure the ink of a fallback font once, however many times that font is made" in {
    val cache    = new SkiaFontCache()
    val typeface = cache.faceFor(AwtFonts.spec(serif(Font.PLAIN, 14))).font.getTypeface
    val tables   = List.fill(3)(cache.glyphInkOf(new org.jetbrains.skia.Font(typeface, 14f)))

    tables.forall(_ eq tables.head) shouldBe true
    (cache.glyphInkOf(new org.jetbrains.skia.Font(typeface, 15f)) eq tables.head) shouldBe false
  }

  it should "keep no more ink tables than faces" in {
    val cache    = new SkiaFontCache(maxFaces = 4)
    val typeface = cache.faceFor(AwtFonts.spec(serif(Font.PLAIN, 14))).font.getTypeface
    (10 to 30).foreach(size => cache.glyphInkOf(new org.jetbrains.skia.Font(typeface, size.toFloat)))

    cache.fallbackInkTables should (be > 0 and be <= 4)
  }
