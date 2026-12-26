package com.serenity.ui.renderer

import java.awt.{Font, GraphicsEnvironment}
import java.nio.file.Paths

import com.serenity.SkiaFrames
import com.serenity.state.models.TextVisualLine
import com.serenity.testkit.{ArgbPixels, AwtFonts, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.fonts.FontFallback
import com.serenity.ui.layout.{CellMetrics, RichTextContext, TextLayoutSnapshot}
import com.serenity.ui.skia.SkiaTestFonts
import com.serenity.ui.theme.{StyledText, TextStyle, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1866: the glyphs of a fallback run are drawn in the fallback font, at the x the row measured them at. The fallback
  * is a test subset font whose 中 is a box 0.9 em wide and 0.8 em tall starting 0.05 em in, so its ink says where and in
  * which font a glyph was drawn.
  */
class SkiaFontFallbackPaintSpec extends AnyFlatSpec with Matchers:

  private val frc       = com.serenity.testkit.TestMeasure.awtFontRenderContext
  private val sizePx    = 14.0f
  private val originX   = 4.0f
  private val white     = RenderColor.fromRgba(255, 255, 255)
  private val black     = RenderColor.fromRgba(0, 0, 0)
  private val whiteArgb = 0xffffffff

  private def registered(resource: String): Font =
    val font = Font.createFont(Font.TRUETYPE_FONT, Paths.get(getClass.getResource(resource).toURI).toFile)
    val _    = GraphicsEnvironment.getLocalGraphicsEnvironment.registerFont(font)
    font

  private val fallback  = FontFallback(Vector(registered("/fonts/SerenityFallbackTest.ttf").getFamily))
  private val proseFont = registered("/fonts/SerenityProseTest.ttf").deriveFont(Font.PLAIN, sizePx)

  private val codeFont =
    Font
      .createFont(Font.TRUETYPE_FONT, Paths.get(getClass.getResource("/fonts/MonaspaceNeon-Regular.otf").toURI).toFile)
      .deriveFont(Font.PLAIN, sizePx)

  private def rowOf(text: String, font: Font): TextVisualLine =
    TextLayoutSnapshot
      .boundedVisualLinesForText(
        text,
        0,
        10_000,
        AwtFonts.spec(font),
        richText = RichTextContext(None, 1.0f, dropCapsEnabled = true, fallback = fallback),
        wrapCache = TestMeasure.wrapCache()
      )
      .head

  private def paint(line: TextVisualLine, font: Font): ArgbPixels =
    val caches = TestMeasure.renderCaches()
    require(SkiaTestFonts.install(caches.backendCaches, "/fonts/SerenityFallbackTest.ttf").isRight)
    val frame   = SkiaFrames.newFrame(200, 60)
    val metrics = CellMetrics(charWidth = 8, lineHeight = line.heightPx, ascent = line.ascentPx)
    val surface = SkiaFrames.surfaceOver(frame, metrics, font, 200, 60, 1.0, persists = false, caches)
    surface.setForegroundColor(black)
    surface.setBackgroundColor(white)
    surface.clearViewport(white)
    CharacterRenderer.renderMeasuredLine(
      surface,
      originX,
      4,
      line.heightPx,
      line.ascentPx,
      line,
      Theme.light,
      styledSegments = Some(List(StyledText(line.text, TextStyle.normal, black, white)))
    )
    frame.pixels

  /** The columns between `fromX` and `untilX` that hold any ink. */
  private def inkColumns(image: ArgbPixels, fromX: Int, untilX: Int): Vector[Int] =
    (fromX until untilX)
      .filter(x => (0 until image.heightPx).exists(y => (0xff000000 | image.rgbAt(x, y)) != whiteArgb))
      .toVector

  /** The share of the ink's bounding box in `[fromX, untilX)` that is inked: the subset 中 is a solid rectangle, which
    * no real CJK glyph is, so a full box says the subset font drew it and not whatever the system has installed.
    */
  private def fillRatio(image: ArgbPixels, fromX: Int, untilX: Int): Double =
    val inked = for
      y <- 0 until image.heightPx
      x <- fromX until untilX
      if (0xff000000 | image.rgbAt(x, y)) != whiteArgb
    yield (x, y)
    if inked.isEmpty then 0.0
    else
      val width  = inked.map(_._1).max - inked.map(_._1).min + 1
      val height = inked.map(_._2).max - inked.map(_._2).min + 1
      inked.size.toDouble / (width * height)

  "A fallback glyph in a prose row" should "be drawn in the fallback font where its caret stops say" in {
    val line  = rowOf("a中b", proseFont)
    val image = paint(line, proseFont)
    val from  = math.ceil((originX + line.row.caretXs(1)).toDouble).toInt
    val until = math.ceil((originX + line.row.caretXs(2)).toDouble).toInt
    val ink   = inkColumns(image, from, until)
    ink should not be empty
    // The subset 中 is a box from 0.05 em to 0.95 em of its one-em cell.
    (ink.head - (originX + line.row.caretXs(1))) shouldBe (0.05f * sizePx) +- 1.0f
    (ink.last + 1 - (originX + line.row.caretXs(1))) shouldBe (0.95f * sizePx) +- 1.0f
    fillRatio(image, from, until) should be > 0.95
  }

  "A wide character in a code row" should "be drawn at its snapped caret, leaving the rest of its two cells empty" in {
    val line  = rowOf("中a", codeFont)
    val image = paint(line, codeFont)
    val cell  = line.row.caretXs(1) / 2
    val gap   = inkColumns(image, (originX + 0.96f * sizePx).toInt + 1, (originX + line.row.caretXs(1) - 1).toInt)
    gap shouldBe empty
    val letter = inkColumns(image, (originX + line.row.caretXs(1)).toInt, (originX + line.row.caretXs(2)).toInt + 1)
    letter should not be empty
    letter.head.toFloat should be >= (originX + 2 * cell - 1)
  }

  "A narrow fallback symbol in a code row" should "be drawn at its caret, with the letter after it on the next cell" in {
    val line   = rowOf("★a", codeFont)
    val image  = paint(line, codeFont)
    val cell   = line.row.caretXs(1)
    val symbol = inkColumns(image, originX.toInt, (originX + cell).toInt)
    symbol should not be empty
    val letter = inkColumns(image, (originX + cell).toInt, (originX + line.row.caretXs(2)).toInt + 1)
    letter should not be empty
    letter.head.toFloat should be >= (originX + cell - 1)
  }
