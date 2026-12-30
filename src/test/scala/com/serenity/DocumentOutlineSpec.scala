package com.serenity

import com.serenity.document.DocumentOutline
import com.serenity.lsp.config.LanguageId
import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph}
import com.serenity.rope.{Balance, Leaf, Rope}
import com.serenity.state.models.{Buffer, BufferId, Document}
import com.serenity.ui.layout.{Location, Symbol, SymbolKind}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DocumentOutlineSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  // `Rope` is sealed, so a test double can no longer extend it directly; it delegates to a real `Leaf`/`Branch` tree
  // while itself extending the still-open `Leaf` purely to satisfy the type system -- every method that matters for
  // this test forwards to `delegate` rather than using anything inherited from `Leaf`.
  final class NonCollectingRope(delegate: Rope) extends Leaf(delegate.collect()):
    override def weight: Int =
      delegate.weight

    override def height: Int =
      delegate.height

    override val newlineCount: Int =
      delegate.newlineCount

    override val lastLineLength: Int =
      delegate.lastLineLength

    override val endsWithNewline: Boolean =
      delegate.endsWithNewline

    override def index(i: Int): Option[Char] =
      delegate.index(i)

    override def splitAt(index: Int): Option[(Rope, Rope)] =
      delegate.splitAt(index)

    override def lineCount: Int =
      delegate.lineCount

    override def getLine(lineIndex: Int): Option[String] =
      delegate.getLine(lineIndex)

    override def lineColumnToOffset(line: Int, column: Int): Int =
      delegate.lineColumnToOffset(line, column)

    override def collect(): String =
      throw AssertionError("outline generation should not materialise the whole buffer")

  object NonCollectingRope:
    def apply(delegate: Rope): NonCollectingRope = new NonCollectingRope(delegate)

  "DocumentOutline" should "extract Markdown headings, with their levels, as document navigation symbols" in {
    val baseBuffer = Buffer
      .fromString(
        BufferId(1),
        """# Chapter One
          |
          |Body
          |
          |## Scene Two
          |not a heading
          |### Beat Three""".stripMargin
      )
    val buffer = baseBuffer.copy(document = baseBuffer.document.copy(language = Some(LanguageId.Markdown)))

    DocumentOutline.forBuffer(buffer) shouldBe List(
      Symbol("Chapter One", SymbolKind.Heading, Location(0, 0), level = Some(1)),
      Symbol("Scene Two", SymbolKind.Heading, Location(4, 0), level = Some(2)),
      Symbol("Beat Three", SymbolKind.Heading, Location(6, 0), level = Some(3))
    )
  }

  it should "ignore heading-shaped lines inside a fenced code block" in {
    val baseBuffer = Buffer
      .fromString(
        BufferId(1),
        """# Chapter One
          |
          |```
          |# not a heading
          |## also not a heading
          |```
          |
          |## Scene Two""".stripMargin
      )
    val buffer = baseBuffer.copy(document = baseBuffer.document.copy(language = Some(LanguageId.Markdown)))

    DocumentOutline.forBuffer(buffer) shouldBe List(
      Symbol("Chapter One", SymbolKind.Heading, Location(0, 0), level = Some(1)),
      Symbol("Scene Two", SymbolKind.Heading, Location(7, 0), level = Some(2))
    )
  }

  it should "produce no outline symbols for a Markdown buffer with no headings" in {
    val baseBuffer = Buffer.fromString(BufferId(1), "Just prose.\n\nMore prose, no headings here.")
    val buffer     = baseBuffer.copy(document = baseBuffer.document.copy(language = Some(LanguageId.Markdown)))

    DocumentOutline.forBuffer(buffer) shouldBe Nil
  }

  it should "leave non-Markdown buffers without document navigation symbols" in {
    val baseBuffer = Buffer.fromString(BufferId(1), "# Not Markdown")
    val buffer     = baseBuffer.copy(document = baseBuffer.document.copy(language = Some(LanguageId.Scala)))

    DocumentOutline.forBuffer(buffer) shouldBe Nil
  }

  it should "extract plaintext paragraph starts as section navigation symbols" in {
    val buffer = Buffer.fromString(
      BufferId(1),
      """Opening line
        |still opening
        |
        |Second section
        |more body
        |
        |A very long section title that should be clipped before it overwhelms the outline panel""".stripMargin
    )

    DocumentOutline.forBuffer(buffer) shouldBe List(
      Symbol("Opening line", SymbolKind.Section, Location(0, 0)),
      Symbol("Second section", SymbolKind.Section, Location(3, 0)),
      Symbol("A very long section title that should be clipped be...", SymbolKind.Section, Location(6, 0))
    )
  }

  it should "extract rich text heading paragraphs, with their levels, as document navigation symbols" in {
    val richDocument = RichTextDocument(
      List(
        RichTextParagraph.plain("Chapter One", role = ParagraphRole.Heading(1)),
        RichTextParagraph.plain("Body"),
        RichTextParagraph.plain("Scene Two", role = ParagraphRole.Heading(2))
      )
    )
    val baseBuffer = Buffer
      .fromString(BufferId(1), "Chapter One\nBody\nScene Two")
    val buffer = baseBuffer.copy(richText = baseBuffer.richText.copy(richTextDocument = Some(richDocument)))

    DocumentOutline.forBuffer(buffer) shouldBe List(
      Symbol("Chapter One", SymbolKind.Heading, Location(0, 0), level = Some(1)),
      Symbol("Scene Two", SymbolKind.Heading, Location(2, 0), level = Some(2))
    )
  }

  it should "leave single-section plaintext buffers without document navigation symbols" in {
    val buffer = Buffer.fromString(BufferId(1), "Only one paragraph")

    DocumentOutline.forBuffer(buffer) shouldBe Nil
  }

  it should "extract Markdown headings without materialising the whole rope" in {
    val content    = NonCollectingRope(Rope("# One\nbody\n## Two"))
    val baseBuffer = Buffer(BufferId(2), Document(content))
    val buffer     = baseBuffer.copy(document = baseBuffer.document.copy(language = Some(LanguageId.Markdown)))

    DocumentOutline.forBuffer(buffer) shouldBe List(
      Symbol("One", SymbolKind.Heading, Location(0, 0), level = Some(1)),
      Symbol("Two", SymbolKind.Heading, Location(2, 0), level = Some(2))
    )
  }

  it should "extract plaintext sections without materialising the whole rope" in {
    val content = NonCollectingRope(Rope("Opening\nbody\n\nSecond\nbody"))
    val buffer  = Buffer(BufferId(3), Document(content))

    DocumentOutline.forBuffer(buffer) shouldBe List(
      Symbol("Opening", SymbolKind.Section, Location(0, 0)),
      Symbol("Second", SymbolKind.Section, Location(3, 0))
    )
  }

  it should "validate rich text headings against buffer lines without materialising the whole rope" in {
    val richDocument = RichTextDocument(
      List(
        RichTextParagraph.plain("Chapter One", role = ParagraphRole.Heading(1)),
        RichTextParagraph.plain("Body")
      )
    )
    val content    = NonCollectingRope(Rope("Chapter One\nBody"))
    val baseBuffer = Buffer(BufferId(4), Document(content))
    val buffer     = baseBuffer.copy(richText = baseBuffer.richText.copy(richTextDocument = Some(richDocument)))

    DocumentOutline.forBuffer(buffer) shouldBe List(
      Symbol("Chapter One", SymbolKind.Heading, Location(0, 0), level = Some(1))
    )
  }
end DocumentOutlineSpec
