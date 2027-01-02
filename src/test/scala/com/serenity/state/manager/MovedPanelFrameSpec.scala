package com.serenity.state.manager

import com.serenity.perf.FramesFromNothing
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec

/** A panel placed by the caret moves when the caret's row does, which a change to the text alone can bring about: the
  * frame's damage then names the text and not the panel.
  */
class MovedPanelFrameSpec extends AnyFlatSpec with FramesFromNothing:

  private def findOpened(state: AppState): AppState =
    ModalStateReducer
      .show(Modal.Find(TextField.of("the"), Vector(FindResult(1, 0)), 0, FindOptions.default), state)
      .state

  for
    scale    <- List(1.0, 1.25, 1.5, 2.0)
    radiusPx <- List(0, 12)
  do
    s"Find at ${scale}x with corners of $radiusPx px" should
      "leave nothing behind as text above the caret moves it down and up" in {
        val session = Session(scale, withCorners(radiusPx))
        session.shouldDrawChangeAsFromNothing("Find opens")(findOpened)
        session.insertBehind("gjpqy ", 0)
        session.deleteBehind("gjpqy ".length, 0)
      }
