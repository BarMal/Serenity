package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.command.{CommandIntent, RichTextIntent}
import com.serenity.richtext.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** After a rich-text document is opened from disk, the app offers once to reformat the headings that keep the
  * formatting they were imported with (#2628): RTF, DOCX and ODT, worded as the owner approved.
  */
class ImportReformatOfferSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(1)

  private val bold = RichTextStyle(marks = Set(InlineMark.Bold))

  private def heading(text: String, style: RichTextStyle = bold): RichTextParagraph =
    RichTextParagraph(List(RichTextRun(text, style)), role = ParagraphRole.Heading(1))

  private def opened(path: Path, paragraphs: RichTextParagraph*): AppState =
    val document = RichTextDocument(paragraphs.toList :+ RichTextParagraph(List(RichTextRun("Body text."))))
    val plain    = Buffer.fromString(bufferId, document.plainText)
    val buffer = plain.copy(
      document = plain.document.copy(filePath = Some(path)),
      richText = plain.richText.withSyncedDocument(Some(document), plain.document.contentVersion)
    )
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(buffers = Map(bufferId -> buffer), bufferOrder = List(bufferId)),
      runtime = AppState.initial.runtime.copy(nextBufferId = BufferId(2))
    )

  private def offered(previous: AppState, current: AppState, path: Path): AppState =
    ImportReformatOffer.afterOpening(previous, current, path, nowNanos = 0L)

  private def question(state: AppState): (Notice, NoticePrompt) =
    NoticeReducer.visible(state).flatMap(notice => notice.prompt.map(notice -> _)) match
      case List(only) => only
      case other      => fail(s"expected one question, got $other")

  "Opening a DOCX whose headings keep their own formatting" should "offer to reformat them, as approved" in {
    val path  = Path.of("reports", "report.docx")
    val after = offered(AppState.initial, opened(path, heading("One"), heading("Two")), path)

    val (notice, prompt) = question(after)
    notice.message shouldBe
      "2 headings in report.docx keep the formatting they were imported with, so heading styles don't change them."
    notice.level shouldBe NoticeLevel.Info
    prompt.actions shouldBe List("Reformat Headings", "Keep Formatting")
    after.runtime.appQuestions.commandFor(prompt.id, 0).map(_.intent) shouldBe
      Some(CommandIntent.RichText(RichTextIntent.ReformatHeadingsIn(bufferId)))
    after.runtime.appQuestions.commandFor(prompt.id, 1) shouldBe None
  }

  it should "count only the headings a reformat would change, in the singular for one" in {
    val path  = Path.of("notes.rtf")
    val after = offered(AppState.initial, opened(path, heading("Kept"), heading("Plain", RichTextStyle.empty)), path)

    question(after)._1.message shouldBe
      "1 heading in notes.rtf keeps the formatting it was imported with, so heading styles don't change it."
  }

  "Opening an RTF or ODT" should "offer too" in {
    List(Path.of("a.rtf"), Path.of("b.odt")).foreach { path =>
      withClue(s"$path: ")(question(offered(AppState.initial, opened(path, heading("Title")), path)))
    }
  }

  "Opening a document" should "offer nothing when no heading keeps formatting of its own" in {
    val path    = Path.of("clean.docx")
    val current = opened(path, heading("Title", RichTextStyle.empty))

    offered(AppState.initial, current, path) should be theSameInstanceAs current
  }

  it should "offer nothing for a file that is not an imported rich-text format" in {
    List(Path.of("notes.md"), Path.of("notes.txt")).foreach { path =>
      val current = opened(path, heading("Title"))
      withClue(s"$path: ")(offered(AppState.initial, current, path) should be theSameInstanceAs current)
    }
  }

  it should "offer nothing when the document was already open, so only an opening from disk asks" in {
    val path    = Path.of("report.docx")
    val current = opened(path, heading("Title"))

    offered(current, current, path) should be theSameInstanceAs current
  }
