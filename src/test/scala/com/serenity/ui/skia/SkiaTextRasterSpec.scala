package com.serenity.ui.skia

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import org.jetbrains.skia.{Font, TextLine}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SkiaTextRasterSpec extends AnyFlatSpec with Matchers:

  private val red   = 0xffff0000
  private val style = SkiaTextRaster.Style("SansSerif", sizePx = 14f, argb = red)

  private def inkColumns(line: SkiaTextRaster.TextImage): Seq[Int] =
    val image = line.image
    (0 until image.widthPx).filter(x => (0 until image.heightPx).exists(y => image.argb(y * image.widthPx + x) != 0))

  "SkiaTextRaster" should "draw a line in the asked colour on a transparent image as tall as the font's line" in {
    val line = SkiaTextRaster.render("Serenity", style, maxWidthPx = None).getOrElse(fail("no image"))
    val ink  = line.image.argb.filter(_ != 0)

    ink should not be empty
    ink.foreach(pixel => (pixel & 0x0000ffff) shouldBe 0)
    ink.exists(pixel => ((pixel >>> 16) & 0xff) >= 250) shouldBe true
    line.image.heightPx should (be >= 14 and be <= 24)
    line.truncated shouldBe false
  }

  it should "fit the image to the text, so a longer line makes a wider image" in {
    val short = SkiaTextRaster.render("Ab", style, None).getOrElse(fail("no image"))
    val long  = SkiaTextRaster.render("Ab and a good deal more", style, None).getOrElse(fail("no image"))

    long.image.widthPx should be > short.image.widthPx * 4
    inkColumns(short).max should be >= short.image.widthPx - 3
  }

  it should "scale with the asked size" in {
    val small = SkiaTextRaster.render("Serenity", style, None).getOrElse(fail("no image"))
    val large = SkiaTextRaster.render("Serenity", style.copy(sizePx = 28f), None).getOrElse(fail("no image"))

    large.image.heightPx should be >= small.image.heightPx * 18 / 10
  }

  it should "end a line too wide for its room with an ellipsis that fits" in {
    val whole = SkiaTextRaster.render("A title far too long to fit the room", style, None).getOrElse(fail("no image"))
    val room  = whole.image.widthPx / 2
    val cut =
      SkiaTextRaster.render("A title far too long to fit the room", style, Some(room)).getOrElse(fail("no image"))

    cut.truncated shouldBe true
    cut.image.widthPx should be <= room
    cut.image.widthPx should be > room / 2
  }

  it should "leave a line that fits its room whole" in {
    val line = SkiaTextRaster.render("Short", style, Some(500)).getOrElse(fail("no image"))
    line.truncated shouldBe false
  }

  it should "make no image for no text" in {
    SkiaTextRaster.render("", style, None) shouldBe None
  }

  it should "close every line it shapes, the ones only measured and the one drawn" in {
    val made = ConcurrentLinkedQueue[(TextLine, Font)]()
    val cut = SkiaTextRaster.renderLines(
      "A title far too long to fit the room",
      style,
      Some(100),
      (text, font) =>
        val line = TextLine.Companion.make(text, font)
        made.add((line, font))
        line
    )

    cut.map(_.truncated) shouldBe Some(true)
    made.size should be > 2
    made.asScala.filterNot((line, _) => line.isClosed) shouldBe empty
    made.asScala.filterNot((_, font) => font.isClosed) shouldBe empty
  }
