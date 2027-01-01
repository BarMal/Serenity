package com.serenity.perf

import com.serenity.keystroke.events.{Event, ModalDismiss, ModalInsertChar, OpenFind, ToggleCommandRunner}
import com.serenity.state.models.SurfaceId
import org.scalatest.flatspec.AnyFlatSpec

/** A panel an animation moves is left out of the page and painted by itself. */
class LiftedPanelFrameSpec extends AnyFlatSpec with FramesFromNothing:

  private def focusedPanel(session: Session): SurfaceId =
    session.state.focusedSurfaceId.getOrElse(fail("no panel has focus"))

  for
    (name, opening)   <- List[(String, Event)]("The palette" -> ToggleCommandRunner, "The find panel" -> OpenFind)
    (scale, radiusPx) <- List((1.0, 12), (1.25, 12), (1.5, 0), (1.5, 12), (2.0, 12))
  do
    val where = s"at ${scale}x with corners of $radiusPx px"

    s"$name, lifted $where," should "leave a page with none of it, kept so while it changes, and come back whole" in {
      val session = Session(scale, withCorners(radiusPx))
      session.damageOf(opening)
      val panel = focusedPanel(session)

      session.lift(panel)
      session.whileLifted(panel)(ModalInsertChar('s'))
      session.putBack(panel)
    }

    it should s"be closed while it is lifted, $where, without a trace" in {
      val session = Session(scale, withCorners(radiusPx))
      session.damageOf(opening)
      val panel = focusedPanel(session)

      session.lift(panel)
      session.whileLifted(panel)(ModalDismiss)
      session.putBack(panel)
    }

    it should s"be, painted over that page $where, the panel the page leaves out" in {
      val session = Session(scale, withCorners(radiusPx))
      session.damageOf(opening)
      val panel = focusedPanel(session)

      session.lift(panel)
      session.paintedOverPage(panel)
    }
