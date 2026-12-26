package com.serenity.state.reducers

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.EditingStateFixtures
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the primary selection holds (#3143): the selected text, as a copy of it would read. */
class PrimarySelectionTextSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def stateWith(content: String, editing: EditingState): AppState =
    val buffer = Buffer.fromString(BufferId(0), content).copy(editing = editing)
    AppState.initial.copy(persisted = AppState.initial.persisted.copy(buffers = Map(BufferId(0) -> buffer)))

  "PrimarySelection.textOf" should "be the selected text" in {
    val selected = EditingStateFixtures(selection = Some(Selection(CursorPosition(0, 4), CursorPosition(0, 9))))
    PrimarySelection.textOf(stateWith("the quick brown fox", selected)) shouldBe Some("quick")
  }

  it should "read the same backwards, whichever end the selection was started from" in {
    val selected = EditingStateFixtures(selection = Some(Selection(CursorPosition(0, 9), CursorPosition(0, 4))))
    PrimarySelection.textOf(stateWith("the quick brown fox", selected)) shouldBe Some("quick")
  }

  it should "join several selections one per line, as a copy does" in {
    val selected = EditingStateFixtures(selections =
      List(
        Selection(CursorPosition(0, 0), CursorPosition(0, 3)),
        Selection(CursorPosition(1, 0), CursorPosition(1, 5))
      )
    )
    PrimarySelection.textOf(stateWith("one two\nthree four", selected)) shouldBe Some("one\nthree")
  }

  it should "span lines" in {
    val selected = EditingStateFixtures(selection = Some(Selection(CursorPosition(0, 4), CursorPosition(1, 5))))
    PrimarySelection.textOf(stateWith("one two\nthree four", selected)) shouldBe Some("two\nthree")
  }

  it should "be nothing with no selection, which leaves the primary selection as it was" in {
    PrimarySelection.textOf(stateWith("one two", EditingStateFixtures(cursors = List(CursorPosition(0, 3))))) shouldBe
      None
  }

  it should "be nothing with no buffer open" in {
    PrimarySelection.textOf(
      AppState.initial.copy(persisted = AppState.initial.persisted.copy(buffers = Map.empty))
    ) shouldBe
      None
  }
