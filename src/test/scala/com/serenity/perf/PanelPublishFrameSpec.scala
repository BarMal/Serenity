package com.serenity.perf

import com.serenity.keystroke.events.{
  Direction,
  Event,
  ModalDeleteBackward,
  ModalDismiss,
  ModalInsertChar,
  ModalNavigate,
  OpenFind,
  RunCommand,
  ToggleCommandRunner
}
import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec

/** A key typed in a panel sends the panel to the screen, not the whole window. */
class PanelPublishFrameSpec extends AnyFlatSpec with FramesFromNothing:

  private val WindowPx = LaptopFrameBenchmarks.LogicalWidthPx.toLong * LaptopFrameBenchmarks.LogicalHeightPx

  private def shareOfWindow(published: Option[List[PixelRect]]): Double =
    published.fold(1.0)(_.map(rect => rect.widthPx.toLong * rect.heightPx).sum.toDouble / WindowPx)

  "A key in the palette" should "publish the palette and no more of the window" in {
    val session = Session()
    session.publishedBy(ToggleCommandRunner)

    val shares = "save".toList.map(letter => shareOfWindow(session.publishedBy(ModalInsertChar(letter))))
    info(shares.map(share => f"$share%.2f").mkString(" "))
    shares.max should be < 0.35
  }

  private val journeys: List[(String, List[Event])] = List(
    "The palette, as its list is moved through, grows and closes" -> (ToggleCommandRunner ::
      "save".toList.map(ModalInsertChar(_)) ::: List(
        ModalNavigate(Direction.Down),
        ModalDeleteBackward,
        ModalInsertChar('q'),
        ModalInsertChar('z'),
        ModalDeleteBackward,
        ModalDismiss
      )),
    "Find, as its matches change" -> (OpenFind :: "the".toList.map(ModalInsertChar(_)) ::: List(ModalDismiss)),
    "A dialog that dims the page" -> (RunCommand("save-as") :: ModalInsertChar('x') :: ModalDismiss :: Nil)
  )

  for
    (name, events)    <- journeys
    (scale, radiusPx) <- List((1.0, 12), (1.25, 12), (1.5, 0), (1.5, 12), (2.0, 12))
  do
    s"$name, at ${scale}x with corners of $radiusPx px," should "publish every pixel that changes" in {
      val session = Session(scale, withCorners(radiusPx))
      events.foreach(session.publishedBy)
    }
