package com.serenity.state.manager

import com.serenity.diagnostics.FrameCounter
import com.serenity.keystroke.events.*
import com.serenity.perf.FramesFromNothing
import org.scalatest.flatspec.AnyFlatSpec

/** A panel with a text field takes the caret from the document, and gives it back. */
class FieldPanelFrameSpec extends AnyFlatSpec with FramesFromNothing:

  private val opening = List[(String, Event)]("Find" -> OpenFind, "The command palette" -> ToggleCommandRunner)

  for (panel, open) <- opening do
    for
      scale    <- List(1.0, 1.25, 1.5, 2.0)
      radiusPx <- List(0, 12)
    do
      s"$panel at ${scale}x with corners of $radiusPx px" should
        "leave the page as if drawn from nothing as it opens, is typed in and closes" in {
          val session = Session(scale, withCorners(radiusPx))
          session.shouldDrawAsFromNothing(
            List(open, ModalInsertChar('s'), ModalInsertChar('e'), ModalDismiss, InsertChar('x'), open, ModalDismiss)
          )
        }

    it should "draw only the caret's row of the document again as it opens, and what it covered as it closes" in {
      val session = Session()
      val whole   = session.rowsDrawnBy(withCorners(4))
      session.countsOf(open)(FrameCounter.RowsDrawn) should be <= 1L
      session.countsOf(ModalDismiss)(FrameCounter.RowsDrawn) should be < whole
    }

  for scale <- List(1.0, 1.5, 2.0) do
    s"Settings browsed and searched in the palette at ${scale}x" should
      "leave the page as if drawn from nothing as the caret passes between the document and the search" in {
        val session = Session(scale)
        session.shouldDrawAsFromNothing(
          ToggleCommandRunner :: "settings".toList.map(ModalInsertChar(_)) :::
            List(Enter, InsertChar('f'), DeleteBackward, InsertChar('f'), Escape, Escape, Escape)
        )
      }
