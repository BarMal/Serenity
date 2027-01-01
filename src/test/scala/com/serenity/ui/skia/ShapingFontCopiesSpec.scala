package com.serenity.ui.skia

import scala.jdk.CollectionConverters.*

import org.jetbrains.skia.shaper.{BidiRun, FontRun, LanguageRun, ScriptRun, Shaper}
import org.jetbrains.skia.{Data, Font, FontMgr, Typeface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Skiko hands each shaping callback a font copied for it, and upstream never frees the copy; the natives this project
  * builds do (`ci/skiko/skiko-free-shaping-fonts.patch`). A copy holds a reference to its typeface, which makes the
  * count exact both ways: it grows when copies are left behind, and falls when one is freed twice.
  */
final class ShapingFontCopiesSpec extends AnyFlatSpec with Matchers:

  private val Shapings = 200

  /** A typeface of this spec's own, so nothing else running takes or drops a reference to it. */
  private def ownTypeface: Typeface =
    val stream = getClass.getResourceAsStream("/fonts/MonaspaceNeon-Regular.otf")
    try
      val bytes = stream.readAllBytes()
      Option(FontMgr.Companion.getDefault().makeFromData(Data.Companion.makeFromBytes(bytes, 0, bytes.length), 0))
        .getOrElse(fail("the bundled font did not load"))
    finally stream.close()

  private def shape(shaper: Shaper, text: String, runs: List[FontRun]): GlyphCollector =
    val collector = new GlyphCollector()
    shaper.shape(
      text,
      runs.iterator.asJava,
      Iterator.single(BidiRun(text.length, 0)).asJava,
      Iterator.single(ScriptRun(text.length, "Latn")).asJava,
      Iterator.single(LanguageRun(text.length, "en")).asJava,
      ShapingFeatures.optionsFor(true),
      Float.MaxValue,
      collector
    )
    collector

  /** How many more references to `face` are held after shaping many times than after shaping once. */
  private def referencesKept(face: Typeface, text: String, runs: List[FontRun]): Int =
    val shaper = Shaper.Companion.make()
    shape(shaper, text, runs).glyphs should have length text.length.toLong
    val before = face.getRefCount
    (1 to Shapings).foreach { _ =>
      val _ = shape(shaper, text, runs)
    }
    face.getRefCount - before

  "Shaping a run of text" should "keep no reference to its typeface" in {
    val face = ownTypeface
    referencesKept(face, "plain", List(FontRun(5, new Font(face, 12f)))) shouldBe 0
  }

  it should "keep none for any of several runs" in {
    val face = ownTypeface
    referencesKept(face, "plain", List(FontRun(2, new Font(face, 12f)), FontRun(5, new Font(face, 20f)))) shouldBe 0
  }

  "The shaped text cache" should "keep no reference to the typeface of Latin text it only read" in {
    val face  = ownTypeface
    val font  = new Font(face, 12f)
    val cache = new SkiaShapedTextCache()
    def read(index: Int): Unit =
      val _ = cache.reading(s"plain text $index", ShapingFont(font, ligatures = true))(_.leftEdgeOf(0))
    read(0)
    val before = face.getRefCount
    (1 to Shapings).foreach(read)
    face.getRefCount shouldBe before
  }
