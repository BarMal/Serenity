package com.serenity.state.manager

import com.serenity.state.models.CursorPosition
import com.serenity.testkit.TestMeasure
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The end of a document whose rows are not all one line tall (#1917): the last screen is the earliest top that paints
  * the last row whole, so the wheel reaches the end and stops there, as a caret moved to the end already does.
  */
class RichTextScrollEndSpec extends AnyFlatSpec with Matchers:

  import RichScrollFixture.*

  "The wheel at the end of a document of headings and large runs" should "bring its last row onto the pane" in {
    val misses = for
      columns <- List(40, 60, 80)
      start    = placed(state(CursorPosition(0, 0), columns))
      scrolled = ScrollBoundary.scrollRows(start, paneId, 100000, TestMeasure.wrapCache())
      top      = buffer(scrolled).viewport
      if paintedRow(scrolled, documentEnd)._1.isEmpty
    yield s"columns=$columns: the wheel stops at (${top.topLine}, ${top.topVisualLine}) without painting the last row"
    misses shouldBe empty
  }

  it should "rest on the last screen" in {
    val misses = for
      columns <- List(40, 60, 80)
      start    = placed(state(CursorPosition(0, 0), columns))
      scrolled = ScrollBoundary.scrollRows(start, paneId, 100000, TestMeasure.wrapCache())
      top      = buffer(scrolled).viewport
      if lastScreen(scrolled) != Some((top.topLine, top.topVisualLine))
    yield s"columns=$columns: rests at (${top.topLine}, ${top.topVisualLine}), the last screen is ${lastScreen(scrolled)}"
    misses shouldBe empty
  }

  // Regression coverage: a caret moved to the end already rests on the last screen; the wheel must agree with it.
  "A caret moved to the end of such a document" should "rest on the last screen" in {
    val misses = for
      columns <- List(40, 60, 80)
      placedState = placed(state(documentEnd, columns))
      top         = buffer(placedState).viewport
      if lastScreen(placedState) != Some((top.topLine, top.topVisualLine))
    yield s"columns=$columns: rests at (${top.topLine}, ${top.topVisualLine}), the last screen is ${lastScreen(placedState)}"
    misses shouldBe empty
  }
