package com.serenity.ui.skia

import java.awt.Font

import com.serenity.testkit.AwtFonts
import com.serenity.ui.layout.TextMeasurer.LineFonts
import com.serenity.ui.renderer.BackendCaches
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class SkiaTextMeasurerOwnerSpec extends AnyFlatSpec with Matchers:

  private val font = AwtFonts.spec(new Font(Font.SERIF, Font.PLAIN, 14))

  "SkiaTextMeasurer.of" should "give an owner one measurer however often it is asked" in {
    val owner = new BackendCaches
    (SkiaTextMeasurer.of(owner) eq SkiaTextMeasurer.of(owner)) shouldBe true
  }

  it should "give two owners two measurers" in {
    (SkiaTextMeasurer.of(new BackendCaches) eq SkiaTextMeasurer.of(new BackendCaches)) shouldBe false
  }

  it should "measure with the faces the owner's surface draws with" in {
    val owner = new BackendCaches
    val _     = SkiaTextMeasurer.of(owner).glyphWidthPx(font, "Hello")
    SkiaTextCaches.of(owner).fonts.size shouldBe 1
    SkiaTextCaches.of(owner).fonts.faceFor(font).font.measureTextWidth("Hello") shouldBe
      SkiaTextMeasurer.of(owner).glyphWidthPx(font, "Hello")
  }

  it should "read the stretches the owner's surface draws, and shape nothing more" in {
    val owner  = new BackendCaches
    val caches = SkiaTextCaches.of(owner)
    val _      = caches.shapedText.stretchOf("café 😀", caches.fonts.faceFor(font).font)
    val shaped = caches.shapedText.shapings

    val _ = SkiaTextMeasurer.of(owner).exactCaretXs("café 😀", 0, LineFonts(font, Vector.empty))

    caches.shapedText.shapings shouldBe shaped
  }

  it should "neither count a shaping nor keep a stretch for text it measures and the surface never draws" in {
    val owner  = new BackendCaches
    val caches = SkiaTextCaches.of(owner)

    val _ = SkiaTextMeasurer.of(owner).exactCaretXs("café 😀", 0, LineFonts(font, Vector.empty))

    (caches.shapedText.shapings, caches.shapedText.lookups) shouldBe (0L, 0L)
  }
