package com.serenity.ui.layout

import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DropCapGlyphSpec extends AnyFlatSpec with Matchers:

  private val font = BundledInterFont.plain(14.0f)

  private def glyphOf(text: String, lines: Int, proseScale: Float = 1.0f): Option[DropCapGlyph] =
    val document = RichTextDocument(List(RichTextParagraph.plain(text, role = ParagraphRole.dropCap(lines))))
    DropCapGlyph.forParagraph(
      FontSpec.fromAwt(font),
      Some(document),
      0,
      ParagraphRole.dropCap(lines),
      proseScale,
      memos
    )

  private val memos = TestMeasure.layoutMemos()

  private def extent = memos.lineExtents.of(FontSpec.fromAwt(font))

  "DropCapGlyph.forParagraph" should "single out the paragraph's first character" in {
    val glyph = glyphOf("Quiet morning", 2).getOrElse(fail("expected a glyph"))

    glyph.text shouldBe "Q"
    glyph.charCount shouldBe 1
    glyph.widthPx should be > 0.0f
  }

  it should "take a character outside the basic plane whole" in {
    val glyph = glyphOf("𝔸lgebra", 2).getOrElse(fail("expected a glyph"))

    glyph.text shouldBe "𝔸"
    glyph.charCount shouldBe 2
  }

  it should "find no glyph for a paragraph that is not a drop cap, has no text, or has no document" in {
    val body = RichTextDocument(List(RichTextParagraph.plain("Quiet")))

    DropCapGlyph.forParagraph(FontSpec.fromAwt(font), Some(body), 0, ParagraphRole.Body, 1.0f, memos) shouldBe None
    glyphOf("", 2) shouldBe None
    DropCapGlyph.forParagraph(FontSpec.fromAwt(font), None, 0, ParagraphRole.dropCap(2), 1.0f, memos) shouldBe None
  }

  it should "put the baseline on the last spanned line's, whatever the letter" in
    List(2, 3, 4).foreach { lines =>
      glyphOf("Tale", lines).map(_.baselinePx) shouldBe Some(extent.ascentPx + (lines - 1) * extent.heightPx)
    }

  it should "grow the glyph with the lines it spans, a two-line one landing between two and three body fonts" in {
    val sizes = List(1, 2, 3, 4).flatMap(lines => glyphOf("Tale", lines).map(_.fontSizePx))

    sizes.zip(sizes.tail).foreach((smaller, larger) => larger should be > smaller)
    sizes(1) should be > 2.0f * font.getSize2D
    sizes(1) should be < 3.0f * font.getSize2D
  }

  it should "reserve at least the room of the cap's lines" in
    List(2, 3).foreach { lines =>
      glyphOf("Tale", lines).map(_.heightPx).getOrElse(0) should be >= lines * extent.heightPx
    }

  it should "reserve the room a descender hangs into below the last line" in {
    val glyph = glyphOf("Quiet", 2).getOrElse(fail("expected a glyph"))
    val tail  = TestMeasure.skiaInk(glyph.font.toAwt, "Q").getBottom.toDouble

    glyph.heightPx.toDouble should be >= glyph.baselinePx + tail
  }

  private def inkRightOf(glyph: DropCapGlyph): Double =
    math.ceil(TestMeasure.skiaInk(glyph.font.toAwt, glyph.text).getRight)

  it should "keep the indent at the glyph's ink right edge plus the gap in em of the body font" in
    List("I", "W", "T", "Q", "J").foreach { letter =>
      val glyph = glyphOf(letter + "ale", 2).getOrElse(fail("expected a glyph"))
      val inkPx = inkRightOf(glyph).toFloat

      glyph.indentPx(0.0f) shouldBe inkPx +- 0.01f
      glyph.indentPx(0.25f) shouldBe (inkPx + 3.5f) +- 0.01f
      glyph.indentPx(2.0f) shouldBe (inkPx + 28.0f) +- 0.01f
    }

  it should "clear the ink of a letter that reaches left of the draw origin" in {
    val glyph = glyphOf("J", 3).getOrElse(fail("expected a glyph"))
    val ink   = TestMeasure.skiaInk(glyph.font.toAwt, "J")

    glyph.indentPx(0.0f).toDouble should be >= ink.getRight.toDouble
  }

  "DropCapLayout.reserve" should "be the glyph's ink edge plus the gap and its height for a drop cap, and nothing otherwise" in {
    val document = RichTextDocument(List(RichTextParagraph.plain("Tale", role = ParagraphRole.dropCap(2))))
    val glyph    = glyphOf("Tale", 2).getOrElse(fail("expected a glyph"))

    val reserved =
      DropCapLayout.reserve(
        FontSpec.fromAwt(font),
        Some(document),
        0,
        ParagraphRole.dropCap(2),
        1.0f,
        gapEm = 1.0f,
        memos = memos
      )

    reserved.indentPx shouldBe (inkRightOf(glyph).toFloat + 14.0f) +- 0.01f
    reserved.heightPx shouldBe glyph.heightPx
    DropCapLayout.reserve(
      FontSpec.fromAwt(font),
      Some(document),
      0,
      ParagraphRole.Body,
      1.0f,
      gapEm = 1.0f,
      memos = memos
    ) shouldBe
      DropCapLayout.Reserve.none
  }
