package com.serenity.state.manager

import com.serenity.perf.FramesFromNothing
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec

/** A dialog's frame ends part of the way down its last cell, as a menu's does, and the page shows in the rest. What it
  * uncovers as it grows, shrinks and closes has to be drawn again, and what it goes on covering must not show through.
  */
class DialogFrameSpec extends AnyFlatSpec with FramesFromNothing:

  private def find(query: String, regex: Boolean = false): Modal =
    Modal.Find(TextField.of(query), Vector(FindResult(1, 0)), 0, FindOptions.default.copy(regex = regex))

  private def opened(modal: Modal)(state: AppState): AppState = ModalStateReducer.show(modal, state).state

  /** The open dialog, holding `modal` now. */
  private def showing(modal: Modal)(state: AppState): AppState =
    state.copy(runtime =
      state.runtime.copy(uiSurfaces =
        state.runtime.uiSurfaces.map(surface =>
          surface.content match
            case SurfaceContent.ModalWorkflow(_) => surface.copy(content = SurfaceContent.ModalWorkflow(modal))
            case _                               => surface
        )
      )
    )

  private val longPattern = "(" + "a lot more words than fit " * 8

  private val steps: List[(String, AppState => AppState)] = List(
    "Find opens"                      -> opened(find("the")),
    "Find has a letter typed in it"   -> showing(find("then")),
    "Find grows to say what is wrong" -> showing(find(longPattern, regex = true)),
    "Find shrinks again"              -> showing(find("the")),
    "Replace takes its place"         -> opened(Modal.ReplaceWorkflow(ReplaceWorkflowState("the", "a"))),
    "a prompt takes its place"        -> opened(Modal.TextPrompt(TextPrompt.gotoLine("12"))),
    "the prompt closes"               -> (_.dismissTopModal),
    "a confirmation opens"            -> opened(Modal.Confirm(ConfirmPrompt.startedInSafeMode(2))),
    "the confirmation closes"         -> (_.dismissTopModal)
  )

  for
    scale    <- List(1.0, 1.25, 1.5, 2.0)
    radiusPx <- List(0, 12)
  do
    s"A dialog at ${scale}x with corners of $radiusPx px" should
      "leave the page as if drawn from nothing as it opens, grows, shrinks and closes" in {
        val session = Session(scale, withCorners(radiusPx))
        // At a scale that is not whole, the tab strip's rounded bottom edge is blended again with every repaint (#3401).
        val topPx = if radiusPx > 0 && !scale.isWhole then 70 else 0
        steps.foreach((label, step) => session.shouldDrawChangeAsFromNothing(label, topPx)(step))
      }

  // Text above the caret can move the caret's row, and Find with it.
  "Text that changes below the caret, under Find" should "leave the page and Find as if drawn from nothing" in {
    val session = Session(2.0, withCorners(0))
    session.shouldDrawChangeAsFromNothing("Find opens")(opened(find("the")))
    val buffer     = session.state.persisted.buffers.values.head
    val belowCaret = buffer.editing.cursors.head.position.line - buffer.viewport.topLine + 1
    (belowCaret until belowCaret + 8).foreach { line =>
      withClue(s"line $line: ") {
        session.insertBehind("gjpqy ", line)
        session.deleteBehind("gjpqy ".length, line)
      }
    }
  }
