package com.serenity.perf

import com.serenity.config.{AppConfig, HeadingsConfig, StatusLinePlacement}
import com.serenity.keystroke.events.{InsertChar, PageDown, PageUp}
import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph, RichTextRun}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A pane's layout can hold more rows than the pane shows, when headings with space around them push the last ones past
  * its bottom edge. Those rows own no pixels: the status row lies where they would be, and must take its new text
  * whole.
  */
class StatusRowUnderHiddenRowsSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private def paragraph(text: String, role: ParagraphRole = ParagraphRole.Body): RichTextParagraph =
    RichTextParagraph(List(RichTextRun(text)), role = role)

  private val document = RichTextDocument(
    (1 to 40).toList.flatMap(section =>
      List(
        paragraph(s"Section $section", ParagraphRole.Heading(2)),
        paragraph("the mage said nothing " * (3 + section % 7)),
        paragraph("and watched the rain fall " * 2)
      )
    )
  )

  /** Each moves the rows past the pane to another height in the status row. */
  private val spacesAbove = List(0.5f, 0.6f, 0.7f, 0.8f, 0.9f, 1.0f, 1.1f, 1.2f)

  private def spaced(above: Float): AppConfig =
    baseConfig
      .withLineNumbers(true)
      .withHeadingsConfig(HeadingsConfig().withLevel(2)(_.copy(spaceBefore = Some(above), spaceAfter = Some(0.5f))))

  for scale <- List(1.0, 1.25, 2.0) do
    s"The status row at ${scale}x" should "show the line paged to as a frame drawn from scratch does" in
      spacesAbove.foreach { above =>
        val session = Session(document, scale, spaced(above))
        (1 to 8).foreach(page => session.apply(PageDown, s"page down $page"))
        (1 to 8).foreach(page => session.apply(PageUp, s"page up $page"))
        withClue(s"$above of a line above each heading: ")(session.mismatches shouldBe Nil)
      }

    s"The last line number at ${scale}x" should "be cut off at the pane's bottom edge in every frame" in
      spacesAbove.foreach { above =>
        val session = Session(document, scale, spaced(above).withStatusLinePlacement(StatusLinePlacement.Off))
        session.placeCursor(1, 3)
        "typed".foreach(letter => session.apply(InsertChar(letter), s"$letter typed"))
        (1 to 4).foreach(page => session.apply(PageDown, s"page down $page"))
        "again".foreach(letter => session.apply(InsertChar(letter), s"$letter typed"))
        withClue(s"$above of a line above each heading: ")(session.mismatches shouldBe Nil)
      }
