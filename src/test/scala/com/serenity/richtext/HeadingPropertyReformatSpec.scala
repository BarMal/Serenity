package com.serenity.richtext

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Reformatting one property of one heading level: only that value goes, only from headings of that level, and only in
  * scope; what a heading carries of its own is read per property.
  */
class HeadingPropertyReformatSpec extends AnyFlatSpec with Matchers:

  private val red  = RichTextStyle(color = Some("#ff0000"), marks = Set(InlineMark.Bold))
  private val blue = RichTextStyle(color = Some("#0000ff"))

  private def heading(text: String, level: Int, style: RichTextStyle, alignment: Option[ParagraphAlignment] = None) =
    RichTextParagraph(List(RichTextRun(text, style)), alignment, ParagraphRole.Heading(level))

  private val document = RichTextDocument(
    List(
      heading("One", 1, red, Some(ParagraphAlignment.Right)),
      heading("Two", 1, blue),
      heading("Sub", 2, red),
      RichTextParagraph(List(RichTextRun("Body", red)))
    )
  )

  "Reformatting the colour of level 1" should "clear only the colour, only from level 1 headings" in {
    val result = document.reformatHeadings(levels = Some(Set(1)), properties = Set(HeadingProperty.Colour))

    result.document.paragraphs.map(_.runs.map(_.style)) shouldBe List(
      List(RichTextStyle(marks = Set(InlineMark.Bold))),
      List(RichTextStyle.empty),
      List(red),
      List(red)
    )
    result.document.paragraphs.map(_.alignment) shouldBe List(Some(ParagraphAlignment.Right), None, None, None)
    result.report shouldBe HeadingReformat.Report(headings = 2, attributes = 2)
  }

  it should "reach only the headings in scope" in {
    val secondOnly = RichTextRange(RichTextPosition(1, 0), RichTextPosition(1, 3))
    val result =
      document.reformatHeadings(Some(secondOnly), levels = Some(Set(1)), properties = Set(HeadingProperty.Colour))

    result.document.paragraphs.map(_.runs.flatMap(_.style.color)) shouldBe
      List(List("#ff0000"), Nil, List("#ff0000"), List("#ff0000"))
  }

  "Reformatting the alignment of level 1" should "clear only a level 1 heading's own alignment" in {
    val result = document.reformatHeadings(levels = Some(Set(1)), properties = Set(HeadingProperty.Alignment))

    result.document.paragraphs.map(_.alignment) shouldBe List(None, None, None, None)
    result.document.paragraphs.head.runs.map(_.style) shouldBe List(red)
  }

  "What a heading carries of its own" should "be read per property" in {
    val own = HeadingReformat.ownValues(document.paragraphs.head)

    own shouldBe HeadingReformat.OwnValues(
      fontSize = None,
      fontFamily = None,
      colour = Some("#ff0000"),
      marks = Set(InlineMark.Bold),
      alignment = Some(ParagraphAlignment.Right)
    )
  }

  it should "count a mark as its own only when every text run has it" in {
    val partly = RichTextParagraph(
      List(RichTextRun("Half ", RichTextStyle(marks = Set(InlineMark.Italic))), RichTextRun("plain")),
      role = ParagraphRole.Heading(1)
    )

    HeadingReformat.ownValues(partly).marks shouldBe empty
  }
