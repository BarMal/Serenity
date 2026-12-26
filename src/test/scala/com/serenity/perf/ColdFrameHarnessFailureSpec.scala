package com.serenity.perf

import com.serenity.keystroke.events.InsertChar
import com.serenity.richtext.{RichTextDocument, RichTextParagraph, RichTextRun}
import com.serenity.testkit.ArgbPixels
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame that differs from the cold one is easier to debug when the failure says which rows the planner drew. */
class ColdFrameHarnessFailureSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private val document = RichTextDocument(
    List("alpha", "beta").map(seed =>
      RichTextParagraph(List(RichTextRun((1 to 40).map(n => s"${seed}word$n").mkString(" "))))
    )
  )

  private def withBlueFlipped(frame: ArgbPixels, x: Int, y: Int): ArgbPixels =
    ArgbPixels.adopting(
      frame.widthPx,
      frame.heightPx,
      frame.argb.updated(y * frame.widthPx + x, frame.argbAt(x, y) ^ 0x000001)
    )

  "A step's plan" should "name the rows an edit made the planner draw" in {
    val session = Session(document, 1.0)
    session(InsertChar('Q'), "edit")
    session.planOfLastFrame.toList.flatMap(_.dirtyRowsByPane.values.flatten) should not be empty
  }

  "The failure for a deliberately mismatching frame" should "report the dirty and preserved rows of that step" in {
    val session = Session(document, 1.0)
    session(InsertChar('Q'), "edit")
    session.mismatches shouldBe empty
    val shown = withBlueFlipped(session.screen, 5, 2)
    val diff  = differing(shown, session.currentState, 1.0)
    diff shouldBe Seq((5, 2))
    val failure = failureLine(1, "edit", diff, session.planOfLastFrame)
    failure should include("step 1 (edit)")
    failure should include("1 px differ")
    failure should include("dirty rows")
    failure should include("pane 0:")
    failure should include("preserved y")
  }

  "The report for a deliberately mismatching frame" should "give the colours, the repaint rects and which pixels fell outside them" in {
    val session = Session(document, 1.0)
    session(InsertChar('Q'), "edit")
    val shown = withBlueFlipped(session.screen, 5, 2)
    val diff  = differing(shown, session.currentState, 1.0)
    val report = coldFrameWith(session.currentState, 1.0) { cold =>
      failureReport(1, "edit", shown, cold, diff, session.planOfLastFrame, 1.0)
    }
    report should include("step 1 (edit)")
    report should include("1 px differ")
    report should include("(5,2)")
    report should include("actual=")
    report should include("expected=")
    report should include("repaint coverage:")
    report should include("repaint")
  }
