package com.serenity.perf

import com.serenity.diagnostics.FrameCounter
import com.serenity.keystroke.events.{
  Direction,
  Event,
  ModalDeleteBackward,
  ModalDismiss,
  ModalInsertChar,
  ModalNavigate,
  OpenFind,
  ToggleCommandRunner
}
import com.serenity.state.manager.EditorMenuFixture
import com.serenity.state.models.ContextMenuChain
import org.scalatest.flatspec.AnyFlatSpec

/** The text under a panel is drawn when the panel leaves it, not with every key typed into the panel. */
class PanelCoverFrameSpec extends AnyFlatSpec with FramesFromNothing:

  private val openAndType: List[Event] =
    ToggleCommandRunner :: "save".toList.map(ModalInsertChar(_)) ::: List(
      ModalNavigate(Direction.Down),
      ModalNavigate(Direction.Up),
      ModalDeleteBackward,
      ModalDeleteBackward,
      ModalInsertChar('q'),
      ModalInsertChar('z'),
      ModalDeleteBackward,
      ModalDismiss
    )

  /** The rows the palette's rounded corners stand on, and those its list leaves as it grows or shrinks. */
  private val MostRowsPerKey = 6L

  "Typing in the palette" should "draw only the text its corners and its list uncover" in {
    val session = Session()
    session.damageOf(ToggleCommandRunner)

    "save".toList.map { letter =>
      val rows = session.countsOf(ModalInsertChar(letter))(FrameCounter.RowsDrawn)
      info(s"'$letter' drew $rows rows")
      rows
    }.max should be <= MostRowsPerKey
  }

  for radiusPx <- List(0, 12) do
    s"Pointing at another row of the context menu with corners of $radiusPx px" should
      "draw none of the text beneath it" in {
        val session = Session(prepare = withCorners(radiusPx))
        session.shouldDrawChangeAsFromNothing("the menu opens")(EditorMenuFixture.opened)
        session.shouldDrawChangeAsFromNothing("the first row")(ContextMenuChain.pointedAt(_, 0, 0))

        session.rowsDrawnBy(ContextMenuChain.pointedAt(_, 0, 1)) shouldBe 0L
      }

  for
    (name, opening)   <- List[(String, Event)]("Find" -> OpenFind, "The palette" -> ToggleCommandRunner)
    (scale, radiusPx) <- List((1.0, 0), (1.0, 12), (1.25, 12), (1.5, 0), (1.5, 12), (2.0, 0), (2.0, 4), (2.0, 12))
  do
    s"$name at ${scale}x with corners of $radiusPx px" should
      "draw none of the page for a letter that finds nothing, and look as if drawn from nothing" in {
        val session = Session(scale, withCorners(radiusPx))
        // At a fractional scale the last row can share a device pixel with the room below it, and is drawn in every frame.
        val drawnAnyway = session.rowsDrawnBy(identity)
        if scale.isWhole then drawnAnyway shouldBe 0L
        session.shouldDrawAsFromNothing(opening :: ModalInsertChar('z') :: ModalInsertChar('q') :: Nil)
        session.countsOf(ModalInsertChar('x'))(FrameCounter.RowsDrawn) shouldBe drawnAnyway
        session.shouldDrawAsFromNothing(ModalInsertChar('z') :: ModalDeleteBackward :: Nil)
        session.countsOf(ModalDeleteBackward)(FrameCounter.RowsDrawn) shouldBe drawnAnyway
        session.insertBehind("gjpqy ", 5)
        session.shouldDrawAsFromNothing(ModalInsertChar('x') :: ModalDismiss :: Nil)
      }

  for (scale, radiusPx) <- List((1.0, 0), (1.0, 12), (1.25, 12), (1.5, 0), (1.5, 12), (2.0, 0), (2.0, 12))
  do
    s"The palette at ${scale}x with corners of $radiusPx px" should
      "leave the page as if drawn from nothing as its list changes and closes" in
      Session(scale, withCorners(radiusPx)).shouldDrawAsFromNothing(openAndType)

  for (where, linesDown) <- List("above" -> 5, "under" -> 18) do
    s"Text that changes $where the palette" should "leave the page and the palette as if drawn from nothing" in {
      val session = Session()
      session.shouldDrawAsFromNothing(ToggleCommandRunner :: ModalInsertChar('s') :: Nil)
      session.insertBehind("gjpqy ", linesDown)
      session.shouldDrawAsFromNothing(ModalInsertChar('a') :: Nil)
      session.deleteBehind("gjpqy ".length, linesDown)
      session.shouldDrawAsFromNothing(ModalInsertChar('v') :: ModalDismiss :: Nil)
    }
