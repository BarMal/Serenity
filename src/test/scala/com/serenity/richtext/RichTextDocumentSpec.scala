package com.serenity.richtext

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RichTextDocumentSpec extends AnyFlatSpec with Matchers:

  "RichTextDocument" should "render plain text by joining paragraphs with newlines" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("First paragraph"),
        RichTextParagraph.plain("Second paragraph")
      )
    )

    document.plainText shouldBe "First paragraph\nSecond paragraph"
  }

  it should "build plain rich text documents from newline-separated text" in {
    val document = RichTextDocument.fromPlainText("First\n\nThird")

    document.paragraphs shouldBe List(
      RichTextParagraph.plain("First"),
      RichTextParagraph.plain(""),
      RichTextParagraph.plain("Third")
    )
    document.plainText shouldBe "First\n\nThird"
  }

  it should "provide indexed paragraph access without changing its list codec shape" in {
    val document = RichTextDocument((1 to 10_000).map(index => RichTextParagraph.plain(s"line-$index")).toList)

    document.paragraphAt(9_999) shouldBe Some(RichTextParagraph.plain("line-10000"))
    document.paragraphAt(10_000) shouldBe None
  }

  it should "normalize empty runs and merge adjacent runs with the same style" in {
    val bold = RichTextStyle(marks = Set(InlineMark.Bold))
    val document = RichTextDocument(
      List(
        RichTextParagraph(
          runs = List(
            RichTextRun("Hello", bold),
            RichTextRun("", bold),
            RichTextRun(" world", bold),
            RichTextRun("!", RichTextStyle.empty)
          )
        )
      )
    )

    document.normalized.paragraphs.head.runs shouldBe List(
      RichTextRun("Hello world", bold),
      RichTextRun("!", RichTextStyle.empty)
    )
  }

  it should "apply an inline mark across a single paragraph range" in {
    val document = RichTextDocument.oneParagraph("alpha beta gamma")
    val marked = document.applyMark(
      RichTextRange(
        start = RichTextPosition(paragraphIndex = 0, offset = 6),
        end = RichTextPosition(paragraphIndex = 0, offset = 10)
      ),
      InlineMark.Italic
    )

    marked.paragraphs.head.runs shouldBe List(
      RichTextRun("alpha ", RichTextStyle.empty),
      RichTextRun("beta", RichTextStyle(marks = Set(InlineMark.Italic))),
      RichTextRun(" gamma", RichTextStyle.empty)
    )
  }

  it should "apply an inline mark across multiple paragraph ranges" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("alpha beta"),
        RichTextParagraph.plain("gamma delta")
      )
    )

    val marked = document.applyMark(
      RichTextRange(
        start = RichTextPosition(paragraphIndex = 0, offset = 6),
        end = RichTextPosition(paragraphIndex = 1, offset = 5)
      ),
      InlineMark.Underline
    )

    marked.paragraphs shouldBe List(
      RichTextParagraph(
        runs = List(
          RichTextRun("alpha ", RichTextStyle.empty),
          RichTextRun("beta", RichTextStyle(marks = Set(InlineMark.Underline)))
        )
      ),
      RichTextParagraph(
        runs = List(
          RichTextRun("gamma", RichTextStyle(marks = Set(InlineMark.Underline))),
          RichTextRun(" delta", RichTextStyle.empty)
        )
      )
    )
  }

  it should "preserve paragraph-level alignment independently from inline marks" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("Centered", alignment = Some(ParagraphAlignment.Center))
      )
    )

    val marked = document.applyMark(
      RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 8)),
      InlineMark.Bold
    )

    marked.paragraphs.head.alignment shouldBe Some(ParagraphAlignment.Center)
    marked.paragraphs.head.runs.head.style.marks shouldBe Set(InlineMark.Bold)
  }

  it should "preserve paragraph roles independently from inline marks" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("Chapter One", role = ParagraphRole.Heading(1))
      )
    )

    val marked = document.applyMark(
      RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 11)),
      InlineMark.Bold
    )

    marked.paragraphs.head.role shouldBe ParagraphRole.Heading(1)
    marked.paragraphs.head.runs.head.style.marks shouldBe Set(InlineMark.Bold)
  }

  it should "preserve drop cap paragraph roles independently from inline marks" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("Chapter One", role = ParagraphRole.DropCap(3))
      )
    )

    val marked = document.applyMark(
      RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 11)),
      InlineMark.Bold
    )

    marked.paragraphs.head.role shouldBe ParagraphRole.DropCap(3)
    marked.paragraphs.head.runs.head.style.marks shouldBe Set(InlineMark.Bold)
  }

  it should "toggle an absent inline mark on across the range" in {
    val document = RichTextDocument.oneParagraph("alpha beta gamma")

    val marked = document.toggleMark(
      RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 10)),
      InlineMark.Bold
    )

    marked.paragraphs.head.runs shouldBe List(
      RichTextRun("alpha ", RichTextStyle.empty),
      RichTextRun("beta", RichTextStyle(marks = Set(InlineMark.Bold))),
      RichTextRun(" gamma", RichTextStyle.empty)
    )
  }

  it should "toggle an existing inline mark off when the whole range already has it" in {
    val document = RichTextDocument
      .oneParagraph("alpha beta gamma")
      .applyMark(
        RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 10)),
        InlineMark.Bold
      )

    val unmarked = document.toggleMark(
      RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 10)),
      InlineMark.Bold
    )

    unmarked.paragraphs.head.runs shouldBe List(
      RichTextRun("alpha beta gamma", RichTextStyle.empty)
    )
  }

  it should "set paragraph roles across the selected paragraph range" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("Chapter One"),
        RichTextParagraph.plain("Opening body"),
        RichTextParagraph.plain("Scene Two")
      )
    )

    val updated = document.setParagraphRole(
      RichTextRange(RichTextPosition(0, 3), RichTextPosition(1, 7)),
      ParagraphRole.Heading(1)
    )

    updated.paragraphs.map(_.role) shouldBe List(
      ParagraphRole.Heading(1),
      ParagraphRole.Heading(1),
      ParagraphRole.Body
    )
    updated.plainText shouldBe document.plainText
  }

  it should "set a drop cap paragraph role across the selected paragraph range" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("Chapter One"),
        RichTextParagraph.plain("Opening body")
      )
    )

    val updated = document.setParagraphRole(
      RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 0)),
      ParagraphRole.DropCap(3)
    )

    updated.paragraphs.map(_.role) shouldBe List(
      ParagraphRole.DropCap(3),
      ParagraphRole.Body
    )
    updated.plainText shouldBe document.plainText
  }

  it should "flag a drop cap paragraph as carrying formatting" in {
    val document = RichTextDocument(List(RichTextParagraph.plain("Chapter One", role = ParagraphRole.DropCap(3))))

    document.hasFormatting shouldBe true
  }

  it should "clamp a non-positive drop cap span to one line via the smart constructor" in {
    ParagraphRole.dropCap(0) shouldBe ParagraphRole.DropCap(1)
    ParagraphRole.dropCap(-5) shouldBe ParagraphRole.DropCap(1)
    ParagraphRole.dropCap() shouldBe ParagraphRole.DropCap(ParagraphRole.DefaultDropCapLines)
  }

  it should "set paragraph alignment across the selected paragraph range" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("Lead"),
        RichTextParagraph.plain("Centered"),
        RichTextParagraph.plain("Tail")
      )
    )

    val updated = document.setParagraphAlignment(
      RichTextRange(RichTextPosition(1, 0), RichTextPosition(2, 2)),
      ParagraphAlignment.Center
    )

    updated.paragraphs.map(_.alignment) shouldBe List(
      None,
      Some(ParagraphAlignment.Center),
      Some(ParagraphAlignment.Center)
    )
    updated.plainText shouldBe document.plainText
  }

  it should "set inline font family, size, and colour across a range" in {
    val document = RichTextDocument.oneParagraph("alpha beta gamma")

    val styled = document
      .setFontFamily(
        RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 10)),
        "Serif"
      )
      .setFontSize(
        RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 10)),
        18.0f
      )
      .setColor(
        RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 10)),
        "#336699"
      )

    styled.paragraphs.head.runs shouldBe List(
      RichTextRun("alpha ", RichTextStyle.empty),
      RichTextRun("beta", RichTextStyle(fontFamily = Some("Serif"), fontSize = Some(18.0f), color = Some("#336699"))),
      RichTextRun(" gamma", RichTextStyle.empty)
    )
    styled.plainText shouldBe document.plainText
  }

  it should "preserve inline style when inserting inside a styled run" in {
    val document = RichTextDocument
      .oneParagraph("alpha beta")
      .applyMark(
        RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 10)),
        InlineMark.Italic
      )

    val updated = document.replaceRange(
      RichTextRange(RichTextPosition(0, 8), RichTextPosition(0, 8)),
      "X"
    )

    updated.plainText shouldBe "alpha beXta"
    updated.paragraphs.head.runs shouldBe List(
      RichTextRun("alpha ", RichTextStyle.empty),
      RichTextRun("beXta", RichTextStyle(marks = Set(InlineMark.Italic)))
    )
  }

  it should "preserve surrounding rich text when replacing across paragraphs" in {
    val bold = RichTextStyle(marks = Set(InlineMark.Bold))
    val source = RichTextDocument(
      List(
        RichTextParagraph(List(RichTextRun("alpha "), RichTextRun("bold", bold)), Some(ParagraphAlignment.Center)),
        RichTextParagraph(
          List(RichTextRun("italic", RichTextStyle(marks = Set(InlineMark.Italic)))),
          Some(ParagraphAlignment.Right)
        )
      )
    )

    val updated = source.replaceRange(
      RichTextRange(RichTextPosition(0, 6), RichTextPosition(1, 0)),
      "plain"
    )

    updated.paragraphs shouldBe List(
      RichTextParagraph(
        List(RichTextRun("alpha plain"), RichTextRun("italic", RichTextStyle(marks = Set(InlineMark.Italic)))),
        Some(ParagraphAlignment.Center)
      )
    )
  }

  it should "preserve paragraph formatting and inline style when splitting a paragraph" in {
    val bold = RichTextStyle(marks = Set(InlineMark.Bold))
    val source = RichTextDocument(
      List(
        RichTextParagraph(
          List(RichTextRun("alpha "), RichTextRun("bold", bold)),
          Some(ParagraphAlignment.Center),
          ParagraphRole.Heading(2)
        )
      )
    )

    val updated = source.replaceRange(
      RichTextRange(RichTextPosition(0, 8), RichTextPosition(0, 8)),
      "\nnew"
    )

    updated.paragraphs shouldBe List(
      RichTextParagraph(
        List(RichTextRun("alpha "), RichTextRun("bo", bold)),
        Some(ParagraphAlignment.Center),
        ParagraphRole.Heading(2)
      ),
      RichTextParagraph(List(RichTextRun("newld", bold)), Some(ParagraphAlignment.Center), ParagraphRole.Heading(2))
    )
  }

  it should "represent an empty document constructed from Nil" in {
    val document = RichTextDocument(Nil)

    document.paragraphs shouldBe Nil
    document.plainText shouldBe ""
    document.plainTextLength shouldBe 0
    document.paragraphAt(0) shouldBe None
    document.hasFormatting shouldBe false
  }

  it should "apply a mark at the boundary of the first paragraph without touching later ones" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("alpha"),
        RichTextParagraph.plain("beta"),
        RichTextParagraph.plain("gamma")
      )
    )

    val marked = document.applyMark(
      RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 5)),
      InlineMark.Bold
    )

    marked.paragraphs.head.runs shouldBe List(RichTextRun("alpha", RichTextStyle(marks = Set(InlineMark.Bold))))
    marked.paragraphs(1) shouldBe RichTextParagraph.plain("beta")
    marked.paragraphs(2) shouldBe RichTextParagraph.plain("gamma")
  }

  it should "apply a mark at the boundary of the last paragraph without touching earlier ones" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph.plain("alpha"),
        RichTextParagraph.plain("beta"),
        RichTextParagraph.plain("gamma")
      )
    )

    val lastIndex = document.paragraphs.length - 1
    val marked = document.applyMark(
      RichTextRange(RichTextPosition(lastIndex, 0), RichTextPosition(lastIndex, 5)),
      InlineMark.Italic
    )

    marked.paragraphs.head shouldBe RichTextParagraph.plain("alpha")
    marked.paragraphs(1) shouldBe RichTextParagraph.plain("beta")
    marked.paragraphs(2).runs shouldBe List(RichTextRun("gamma", RichTextStyle(marks = Set(InlineMark.Italic))))
  }

  it should "accumulate correctly across a chain of sequential edits" in {
    val initial = RichTextDocument.oneParagraph("alpha beta gamma")

    val afterBold = initial.applyMark(
      RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 5)),
      InlineMark.Bold
    )
    val afterInsert = afterBold.replaceRange(RichTextRange(RichTextPosition(0, 5), RichTextPosition(0, 5)), "!")
    val afterSplit  = afterInsert.replaceRange(RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 6)), "\n")
    val afterRole = afterSplit.setParagraphRole(
      RichTextRange(RichTextPosition(1, 0), RichTextPosition(1, 0)),
      ParagraphRole.Heading(1)
    )

    afterRole.plainText shouldBe "alpha!\n beta gamma"
    afterRole.paragraphs.head.runs shouldBe List(
      RichTextRun("alpha!", RichTextStyle(marks = Set(InlineMark.Bold)))
    )
    afterRole.paragraphs(1).role shouldBe ParagraphRole.Heading(1)
    afterRole.paragraphs(1).plainText shouldBe " beta gamma"
  }

  it should "be equal across different construction paths that yield the same flattened content" in {
    val direct = RichTextDocument(
      List(
        RichTextParagraph.plain("alpha"),
        RichTextParagraph.plain("beta"),
        RichTextParagraph.plain("gamma")
      )
    )

    // Reach the same three paragraphs via split/link (replaceSlice) instead of a fresh fromParagraphs build,
    // so the underlying ParagraphTree shape differs even though the flattened content is identical.
    val viaEdit = RichTextDocument(List(RichTextParagraph.plain("alpha"), RichTextParagraph.plain("gamma")))
      .replaceRange(
        RichTextRange(RichTextPosition(1, 0), RichTextPosition(1, 0)),
        "beta\n"
      )

    viaEdit.paragraphs shouldBe direct.paragraphs
    viaEdit shouldBe direct
    viaEdit.hashCode() shouldBe direct.hashCode()
  }

  private val boldStyle = RichTextStyle(marks = Set(InlineMark.Bold))

  private def linesDocument(count: Int): RichTextDocument =
    RichTextDocument((0 until count).map(index => RichTextParagraph.plain(s"line-$index")).toList)

  private def indicesNotReferenceEqual(before: RichTextDocument, after: RichTextDocument): List[Int] =
    before.paragraphs
      .zip(after.paragraphs)
      .zipWithIndex
      .collect { case ((previous, next), index) if !(previous eq next) => index }

  it should "keep paragraphs an in-paragraph edit did not touch reference-equal to the previous document's" in {
    val document = linesDocument(200)

    val edited = document
      .replaceRange(RichTextRange(RichTextPosition(120, 4), RichTextPosition(120, 4)), "x")
      .normalized

    edited.paragraphAt(120).map(_.plainText) shouldBe Some("linex-120")
    indicesNotReferenceEqual(document, edited) shouldBe List(120)
  }

  it should "keep untouched paragraphs reference-equal through a styled insertion followed by normalisation" in {
    val document = linesDocument(200)

    val inserted = document.replaceRange(RichTextRange(RichTextPosition(7, 0), RichTextPosition(7, 0)), "new ")
    val styled = inserted
      .updateInlineStyle(RichTextRange(RichTextPosition(7, 0), RichTextPosition(7, 4)))(_ => boldStyle)
      .normalized

    styled.paragraphAt(7).map(_.runs) shouldBe Some(List(RichTextRun("new ", boldStyle), RichTextRun("line-7")))
    indicesNotReferenceEqual(document, styled) shouldBe List(7)
  }

  it should "keep paragraphs around a newline-splitting edit reference-equal to their pre-edit counterparts" in {
    val document = linesDocument(50)

    val split = document
      .replaceRange(RichTextRange(RichTextPosition(10, 2), RichTextPosition(10, 2)), "\n")
      .normalized

    val unchangedBefore = split.paragraphs.take(10).zip(document.paragraphs.take(10))
    val shiftedAfter    = split.paragraphs.drop(12).zip(document.paragraphs.drop(11))
    split.paragraphs.map(_.plainText).slice(10, 12) shouldBe List("li", "ne-10")
    shiftedAfter.length shouldBe 39
    (unchangedBefore ++ shiftedAfter).filterNot((next, previous) => next eq previous) shouldBe empty
  }

  it should "normalise every paragraph of a document that was not normalised before an edit" in {
    val document = RichTextDocument(
      List(
        RichTextParagraph(
          List(RichTextRun("Hello", boldStyle), RichTextRun("", boldStyle), RichTextRun(" world", boldStyle))
        ),
        RichTextParagraph(List(RichTextRun("a"), RichTextRun("b"))),
        RichTextParagraph.plain("")
      )
    )

    val edited = document.replaceRange(RichTextRange(RichTextPosition(1, 1), RichTextPosition(1, 1)), "X")

    edited.paragraphs.map(_.runs) shouldBe List(
      List(RichTextRun("Hello world", boldStyle)),
      List(RichTextRun("aXb")),
      Nil
    )
  }

  it should "normalise to the same paragraphs as normalising each flattened paragraph, whatever edits came before" in {
    val unnormalised = RichTextDocument(
      List(
        RichTextParagraph(
          List(RichTextRun("alpha", boldStyle), RichTextRun("", boldStyle), RichTextRun(" beta", boldStyle))
        ),
        RichTextParagraph.plain(""),
        RichTextParagraph(List(RichTextRun("gam"), RichTextRun("ma"))),
        RichTextParagraph.plain("delta")
      )
    )
    val range = RichTextRange(RichTextPosition(2, 1), RichTextPosition(3, 2))
    val edits: List[RichTextDocument => RichTextDocument] = List(
      _.applyMark(range, InlineMark.Italic),
      _.toggleMark(range, InlineMark.Bold),
      _.setFontSize(range, 18.0f),
      _.setParagraphRole(range, ParagraphRole.Heading(2)),
      _.replaceRange(range, "one\ntwo"),
      _.replaceRange(RichTextRange(RichTextPosition(3, 1), RichTextPosition(3, 1)), "z"),
      _.normalized.applyMark(RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 5)), InlineMark.Italic)
    )

    edits.foreach { edit =>
      val edited = edit(unnormalised)
      edited.normalized.paragraphs shouldBe edited.paragraphs.map(_.normalized)
      edited.normalized.paragraphs.forall(_.isNormalized) shouldBe true
    }
  }

  it should "merge runs an edit leaves adjacent with the same style when normalised" in {
    val document = RichTextDocument.oneParagraph("alpha beta").normalized
    val range    = RichTextRange(RichTextPosition(0, 2), RichTextPosition(0, 6))

    val marked = document.applyMark(range, InlineMark.Bold)

    marked.normalized.paragraphs.head.runs shouldBe List(
      RichTextRun("al"),
      RichTextRun("pha ", boldStyle),
      RichTextRun("beta")
    )
    marked.updateInlineStyle(range)(_ => RichTextStyle.empty).normalized.paragraphs.head.runs shouldBe List(
      RichTextRun("alpha beta")
    )
  }

  "RichTextParagraph" should "cache its plain text and report its length without changing equality" in {
    val paragraph = RichTextParagraph(List(RichTextRun("ab", boldStyle), RichTextRun("cd")))

    (paragraph.plainText eq paragraph.plainText) shouldBe true
    paragraph.plainTextLength shouldBe 4
    paragraph shouldBe RichTextParagraph(List(RichTextRun("ab", boldStyle), RichTextRun("cd")))
  }
