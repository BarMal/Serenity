package com.serenity.perf

import com.serenity.keystroke.events.{Direction, ModalDismiss, ModalInsertChar, ModalNavigate, OpenFind, RunCommand}
import org.scalatest.flatspec.AnyFlatSpec

/** A dialog dims the page behind it once. A key in the dialog leaves the page as the last frame drew it, dimmed
  * already, so each frame is held against one drawn from nothing.
  */
class DialogBackdropFrameSpec extends AnyFlatSpec with FramesFromNothing:

  "The page behind Save As" should "be dimmed once, however much is typed" in {
    val session = Session()
    session.damageOf(RunCommand("save-as"))
    session.state.runtime.modalStack should have size 1

    session.shouldDrawAsFromNothing("chapter".toList.map(ModalInsertChar(_)))
  }

  it should "be dimmed once where it changes while the dialog is open" in {
    val session = Session()
    session.damageOf(RunCommand("save-as"))

    session.shouldDrawAsFromNothing(ModalInsertChar('a') :: Nil)
    session.insertBehind("gjpqy ")
    session.deleteBehind("gjpqy ".length)
    session.shouldDrawAsFromNothing(ModalInsertChar('b') :: Nil)
  }

  it should "be as it was wherever the dialog moves off it or changes size" in {
    val session = Session()
    session.shouldDrawAsFromNothing(
      RunCommand("save-as") :: ModalNavigate(Direction.Down) :: ModalNavigate(Direction.Down) ::
        ModalNavigate(Direction.Up) :: ModalInsertChar('x') :: ModalDismiss :: Nil
    )
  }

  "The page behind a panel that dims nothing" should "be drawn as before" in {
    val session = Session()
    session.shouldDrawAsFromNothing(OpenFind :: "zq".toList.map(ModalInsertChar(_)) ::: List(ModalDismiss))
  }
