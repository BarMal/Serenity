package com.serenity.perf

import com.serenity.keystroke.events.{DeleteBackward, InsertChar, PageDown, PageUp, ScrollDown, ScrollUp}
import com.serenity.richtext.{RichTextDocument, RichTextParagraph, RichTextRun, RichTextStyle}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A page of small type holds more rows than the pane has rows of its own font. */
class FinePrintFramesSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private val clauses = RichTextDocument((1 to 300).toList.map { line =>
    val style = if line % 5 == 0 then RichTextStyle.empty else RichTextStyle.empty.withFontSize(6f)
    RichTextParagraph(List(RichTextRun(s"clause $line of the agreement, set as small as it will go", style)))
  })

  "Typing, scrolling and paging through small type" should "leave the frame as one drawn from scratch" in
    List(1.0, 1.25, 2.0).foreach { scale =>
      val session = Session(clauses, scale)
      session.markModified()
      session.placeCursor(6, 4)
      "abc".foreach(letter => session.apply(InsertChar(letter), s"$letter typed"))
      session.apply(DeleteBackward, "one taken back")
      session.apply(InsertChar('\n'), "a line broken")
      session.apply(ScrollDown(3), "scrolled down")
      session.apply(ScrollDown(1), "scrolled one more")
      session.apply(ScrollUp(2), "scrolled up")
      session.apply(PageDown, "paged down")
      session.apply(PageDown, "paged down again")
      session.apply(PageUp, "paged up")
      session.apply(ScrollDown(5000), "scrolled to the end")
      session.apply(ScrollUp(3), "scrolled up from the end")
      withClue(s"scale $scale: ")(session.mismatches shouldBe Nil)
    }
