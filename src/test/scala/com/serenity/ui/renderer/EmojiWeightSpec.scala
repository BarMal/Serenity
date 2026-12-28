package com.serenity.ui.renderer

import com.serenity.ReferenceFrames
import com.serenity.state.models.TextVisualLine
import com.serenity.testkit.{ArgbPixels, BundledFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.fonts.{FontFallback, FontLoader}
import com.serenity.ui.layout.{CellMetrics, RichTextContext, TextLayoutSnapshot}
import com.serenity.ui.theme.{StyledText, TextStyle, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1866 PR B: bold text takes the bundled Bold emoji face, in the measured layout and in paint. Java2D cannot select a
  * variable font's weight axis, so a bold glyph from a variable file would be synthetic emboldening, which also widens
  * the advance; the emoji advance must not change with weight, and the glyph must get heavier.
  */
class EmojiWeightSpec extends AnyFlatSpec with Matchers:

  private val sizePx    = 28.0f
  private val white     = RenderColor.fromRgba(255, 255, 255)
  private val black     = RenderColor.fromRgba(0, 0, 0)
  private val whiteArgb = 0xffffffff
  private val grin      = Character.toString(0x1f600)

  private val fallback = FontFallback(Vector.empty, FontLoader.emojiFontFamily)

  private def fontOf(bold: Boolean): FontSpec = BundledFontSpecs.proseTest(sizePx).copy(bold = bold)

  private def rowOf(text: String, bold: Boolean): TextVisualLine =
    TextLayoutSnapshot
      .boundedVisualLinesForText(
        text,
        0,
        10_000,
        fontOf(bold),
        richText = RichTextContext(None, 1.0f, dropCapsEnabled = true, fallback = fallback),
        wrapCache = TestMeasure.wrapCache()
      )
      .head

  private def emojiAdvance(bold: Boolean): Float =
    rowOf(s"a${grin}b", bold).widthPx - rowOf("ab", bold).widthPx

  private def textStyle(bold: Boolean): TextStyle = if bold then TextStyle.bold else TextStyle.normal

  private def paint(bold: Boolean): ArgbPixels =
    val line      = rowOf(grin, bold)
    val metrics   = CellMetrics(charWidth = 8, lineHeight = line.heightPx, ascent = line.ascentPx)
    val reference = ReferenceFrames.over(120, 80, metrics, fontOf(bold = false), 120, 80)
    val surface   = reference.surface
    surface.setForegroundColor(black)
    surface.setBackgroundColor(white)
    surface.clearViewport(white)
    CharacterRenderer.renderMeasuredLine(
      surface,
      4.0f,
      4,
      line.heightPx,
      line.ascentPx,
      line,
      Theme.light,
      styledSegments = Some(List(StyledText(line.text, textStyle(bold), black, white)))
    )
    reference.pixels

  private def ink(image: ArgbPixels): Int =
    (for
      y <- 0 until image.heightPx
      x <- 0 until image.widthPx
      if (0xff000000 | image.rgbAt(x, y)) != whiteArgb
    yield 1).size

  "Emoji in a measured row" should "measure the same advance in bold as in regular" in {
    emojiAdvance(bold = true) shouldBe emojiAdvance(bold = false) +- 0.01f
  }

  it should "measure the advance of the bundled emoji face, not zero" in {
    emojiAdvance(bold = false) should be > (sizePx / 2)
  }

  "A painted emoji" should "get heavier when the text is bold" in {
    ink(paint(bold = true)) should be > (ink(paint(bold = false)) * 1.05).toInt
  }

  it should "draw something at all in regular" in {
    ink(paint(bold = false)) should be > 50
  }
