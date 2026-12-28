package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{DeleteBackward, Event, FindNext, InsertChar, InsertText, NewLine}
import com.serenity.rope.Balance
import com.serenity.setCursorPosition
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.models.{AppState, BufferId, CursorPosition, FindHighlights, FindResult, FindState}
import com.serenity.state.reducers.ModalEventReducer
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A key typed before a found word leaves its find highlight on that word in the very next state, as a squiggle or a
  * comment stays on its word (#1924), instead of every highlight going until the search runs again.
  */
class FindResultsFollowTheirTextSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val text = "a word here\nand a word there\nno match\nlast word"

  private val found =
    FindState("word", Vector(FindResult(0, 2), FindResult(1, 6), FindResult(3, 5)), currentIndex = 1)

  private def typed(line: Int, column: Int, events: Event*): (AppState, BufferId) =
    typedInto(text, Some(found), line, column, events*)

  /** `events` applied from (`line`, `column`) to `content` holding `stored` with no find open: dismissed, or not yet
    * opened in this buffer.
    */
  private def typedInto(
    content: String,
    stored: Option[FindState],
    line: Int,
    column: Int,
    events: Event*
  ): (AppState, BufferId) =
    val (stateManager, bufferId) = LaptopFrameBenchmarks.stateManagerHolding(content)
    stateManager
      .updateState(state =>
        state.copy(persisted =
          state.persisted
            .copy(buffers = state.persisted.buffers.updatedWith(bufferId)(_.map(_.copy(findState = stored))))
        )
      )
      .unsafeRunSync()
    val paneId = stateManager.getCurrentState
      .unsafeRunSync()
      .persisted
      .layout
      .editorPanes
      .keys
      .headOption
      .getOrElse(fail("no editor pane"))
    stateManager.setCursorPosition(paneId, line, column).unsafeRunSync()
    events.foreach(event => stateManager.applyEvent(event).unsafeRunSync())
    (stateManager.getCurrentState.unsafeRunSync(), bufferId)

  /** The text under each highlight the stored results paint on `lines`. */
  private def highlighted(state: AppState, bufferId: BufferId, lines: Set[Int]): List[String] =
    val buffer  = state.persisted.buffers(bufferId)
    val content = buffer.document.content
    buffer.findState.fold(List.empty[String]) { findState =>
      FindHighlights.onLines(content, findState, lines).toList.sortBy(_._1).flatMap { (line, highlights) =>
        highlights
          .flatMap(highlight => content.getLine(line).map(_.substring(highlight.start.column, highlight.end.column)))
      }
    }

  "A find highlight" should "stay on its word when a key is typed before it on its line" in {
    val (state, bufferId) = typed(1, 0, InsertChar('x'))
    highlighted(state, bufferId, Set(0, 1, 2, 3)) shouldBe List("word", "word", "word")
    state.persisted.buffers(bufferId).findState.map(_.results) shouldBe
      Some(Vector(FindResult(0, 2), FindResult(1, 7), FindResult(3, 5)))
  }

  it should "move down with its word when a line is added above it" in {
    val (state, bufferId) = typed(0, 0, NewLine)
    state.persisted.buffers(bufferId).findState.map(_.results) shouldBe
      Some(Vector(FindResult(1, 2), FindResult(2, 6), FindResult(4, 5)))
    highlighted(state, bufferId, Set(0, 1, 2, 3, 4)) shouldBe List("word", "word", "word")
  }

  it should "keep which result is current through an edit" in {
    val (state, bufferId) = typed(0, 0, InsertChar('x'))
    state.persisted.buffers(bufferId).findState.map(_.currentIndex) shouldBe Some(1)
  }

  it should "not paint a result whose word an edit broke, until the search runs again" in {
    val (state, bufferId) = typed(1, 8, InsertChar('x'))
    highlighted(state, bufferId, Set(0, 1, 2, 3)) shouldBe List("word", "word")
  }

  "F3 after find is dismissed" should "reach a match typed since the dismissal" in {
    val (state, bufferId) = typedInto(text, Some(found), 2, 8, InsertText(" word"))
    val stepped           = stepFrom(state, bufferId, CursorPosition(2, 0))
    stepped.persisted.buffers(bufferId).editing.cursorPositions shouldBe List(CursorPosition(2, 9))
  }

  it should "find nothing, and paint nothing, once an edit deletes the last match" in {
    val single = FindState("word", Vector(FindResult(0, 4)), currentIndex = 0)
    val (state, bufferId) =
      typedInto("one word\nend", Some(single), 0, 8, DeleteBackward, DeleteBackward, DeleteBackward, DeleteBackward)
    val stepped = stepFrom(state, bufferId, CursorPosition(1, 0))
    stepped.persisted.buffers(bufferId).editing.cursorPositions shouldBe List(CursorPosition(1, 0))
    stepped.persisted.buffers(bufferId).findState shouldBe None
    FindHighlights.paintedFindState(stepped, bufferId) shouldBe None
  }

  "An edit with find closed" should "schedule no search when the buffer holds no find results" in {
    val (before, bufferId) = typedInto(text, None, 0, 0)
    val (after, _)         = typedInto(text, None, 0, 0, InsertText("word "))
    after.persisted.buffers(bufferId).findState shouldBe None
    ModalEventReducer.findRefreshDue(before, after) shouldBe None
  }

  /** F3 from `caret` in a fresh manager holding `state`'s buffer: the state manager spec helpers set a caret only
    * before events run, so the step is replayed from the edited text and the carried results.
    */
  private def stepFrom(state: AppState, bufferId: BufferId, caret: CursorPosition): AppState =
    val buffer = state.persisted.buffers(bufferId)
    typedInto(buffer.document.content.collect(), buffer.findState, caret.line, caret.column, FindNext)._1
