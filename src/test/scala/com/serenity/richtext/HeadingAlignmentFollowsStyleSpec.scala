package com.serenity.richtext

import com.serenity.richtext.ParagraphAlignment.{Center, Justify, Left, Right}
import com.serenity.session.given
import io.circe.Json
import io.circe.syntax.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A paragraph's alignment is its own or absent: an absent one follows the heading style, an explicit left stays left,
  * and reformatting a heading frees it of its own so it follows the style. Each save format keeps the difference.
  */
class HeadingAlignmentFollowsStyleSpec extends AnyFlatSpec with Matchers:

  private def heading(text: String, alignment: Option[ParagraphAlignment]): RichTextParagraph =
    RichTextParagraph(List(RichTextRun(text)), alignment, ParagraphRole.Heading(1))

  private def body(text: String, alignment: Option[ParagraphAlignment]): RichTextParagraph =
    RichTextParagraph(List(RichTextRun(text)), alignment, ParagraphRole.Body)

  private val imported = RichTextDocument(
    List(
      heading("Left", Some(Left)),
      heading("Right", Some(Right)),
      heading("Justified", Some(Justify)),
      body("Aside", Some(Right))
    )
  )

  "Reformatting headings" should "free every heading of its own alignment and leave a body paragraph's" in {
    val result = imported.reformatHeadings()

    result.document.paragraphs.map(_.alignment) shouldBe List(None, None, None, Some(Right))
    result.report shouldBe HeadingReformat.Report(headings = 3, attributes = 3)
  }

  it should "leave a heading that follows the style as it is" in {
    val following = RichTextDocument(List(heading("Plain", None)))

    following.reformatHeadings().report shouldBe HeadingReformat.Report.none
  }

  "Aligning a paragraph" should "give it an alignment of its own, left included" in {
    val document = RichTextDocument(List(heading("Title", None)))
    val range    = RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 0))

    document.setParagraphAlignment(range, Left).paragraphs.map(_.alignment) shouldBe List(Some(Left))
  }

  private val mixed = RichTextDocument(
    List(heading("Follows", None), heading("Left", Some(Left)), heading("Centred", Some(Center)), body("Body", None))
  )

  private val expected = List(None, Some(Left), Some(Center), None)

  "DOCX" should "keep absent, explicit left and centred alignments through a write and a read" in {
    val decoded = DocxDocumentCodec.readBytes(DocxDocumentCodec.writeBytes(mixed)).fold(throw _, identity)

    decoded.paragraphs.map(_.alignment) shouldBe expected
  }

  "ODT" should "keep absent, explicit left and centred alignments through a write and a read" in {
    val decoded = OdtDocumentCodec.readBytes(OdtDocumentCodec.writeBytes(mixed)).fold(throw _, identity)

    decoded.paragraphs.map(_.alignment) shouldBe expected
  }

  "RTF" should "keep absent, explicit left and centred alignments through a write and a read" in {
    val decoded = RtfDocumentCodec.readBytes(RtfDocumentCodec.writeBytes(mixed)).fold(throw _, identity)

    decoded.paragraphs.map(_.alignment) shouldBe expected
  }

  "A session" should "keep absent, explicit left and centred alignments through a save and a restore" in {
    mixed.paragraphs.map(_.asJson.as[RichTextParagraph].map(_.alignment)) shouldBe expected.map(scala.util.Right(_))
  }

  it should "restore a paragraph saved as left before alignments could be absent as following the style" in {
    val saved = Json.obj(
      "runs"      -> List(RichTextRun("Old")).asJson,
      "alignment" -> Json.fromString("Left"),
      "role"      -> (ParagraphRole.Heading(1): ParagraphRole).asJson
    )

    saved.as[RichTextParagraph].map(_.alignment) shouldBe scala.util.Right(None)
  }

  it should "restore a paragraph saved as centred before alignments could be absent as centred" in {
    val saved = Json.obj(
      "runs"      -> List(RichTextRun("Old")).asJson,
      "alignment" -> Json.fromString("Center"),
      "role"      -> (ParagraphRole.Body: ParagraphRole).asJson
    )

    saved.as[RichTextParagraph].map(_.alignment) shouldBe scala.util.Right(Some(Center))
  }

  it should "still write the alignment an older build reads" in {
    heading("Follows", None).asJson.hcursor.get[String]("alignment") shouldBe scala.util.Right("Left")
    heading("Centred", Some(Center)).asJson.hcursor.get[String]("alignment") shouldBe scala.util.Right("Center")
  }
