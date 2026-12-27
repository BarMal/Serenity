package com.serenity.ui.skia

import com.serenity.testkit.TestFontSpecs
import com.serenity.ui.layout.TextMeasurer.LineFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A wrap measures the same candidate row again and again, and text that `TextLine` draws (here, an emoji with no
  * fallback font to be found) costs milliseconds to shape, so the measurer shapes a given text in a given font once.
  */
class SkiaDrawnOriginsMemoSpec extends AnyFlatSpec with Matchers:

  private val faces     = new SkiaFontCache()
  private val stretches = new SkiaShapedTextCache(fallbacks = FallbackFonts.unavailable)
  private val measurer  = new SkiaTextMeasurer(faces, stretches)
  private val fonts     = LineFonts(TestFontSpecs.logical("SansSerif", 14), Vector.empty)

  private val drawnByTextLine = "a \ud83d\udc69\u200d\ud83d\udc67 and \u2764\ufe0f here"

  "Measuring text that TextLine draws" should "shape it once, however often its carets are asked for" in {
    val first  = measurer.exactCaretXs(drawnByTextLine, 0, fonts)
    val shaped = stretches.lineShapings
    val again  = measurer.exactCaretXs(drawnByTextLine, 0, fonts)

    shaped should be > 0L
    stretches.lineShapings shouldBe shaped
    again.toVector shouldBe first.toVector
  }

  it should "shape a different text afresh" in {
    val _      = measurer.exactCaretXs(drawnByTextLine, 0, fonts)
    val shaped = stretches.lineShapings
    val _      = measurer.exactCaretXs(drawnByTextLine + " more", 0, fonts)

    stretches.lineShapings should be > shaped
  }
