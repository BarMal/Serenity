package com.serenity.state.manager

import java.nio.file.Path
import java.time.{ZoneOffset, ZonedDateTime}

import com.serenity.rope.{Balance, Rope}
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** When today's tally of words (#3225) takes a count: at once on moving to another document, on a save, and when the
  * book is read again; after a pause in typing otherwise. Never on a keystroke itself.
  */
class WritingDaysSyncSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def withFile(state: AppState, path: Path, text: String = ""): (AppState, BufferId) =
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(state)
    val buffer             = opened.persisted.buffers(bufferId)
    val named              = buffer.copy(document = buffer.document.copy(filePath = Some(path), content = Rope(text)))
    val held =
      opened.copy(persisted = opened.persisted.copy(buffers = opened.persisted.buffers.updated(bufferId, named)))
    (EditorState.focusBuffer(EditorState.rebalancePanes(held, Some(bufferId)), bufferId), bufferId)

  private def edited(state: AppState, bufferId: BufferId, text: String): AppState =
    state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updatedWith(bufferId)(
          _.map(b => b.copy(document = b.document.copy(content = Rope(text))))
        )
      )
    )

  "A count" should "be taken at once on moving to another document" in {
    val (first, _)  = withFile(AppState.initial, Path.of("/notes/one.md"))
    val (second, _) = withFile(first, Path.of("/notes/two.md"))

    WritingDaysSync.countDue(second, first) shouldBe true
  }

  it should "be taken at once when the document is saved" in {
    val (state, id) = withFile(AppState.initial, Path.of("/notes/one.md"))
    val saved = state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updatedWith(id)(_.map(b => b.copy(document = b.document.markedSaved)))
      )
    )

    WritingDaysSync.countDue(saved, state) shouldBe true
  }

  it should "be taken at once when the book is read again" in {
    val (state, _) = withFile(AppState.initial, Path.of("/books/night/01.md"))
    val read =
      state.copy(runtime = state.runtime.copy(bookOutline = Some(BookOutline(Path.of("/books/night"), Vector.empty))))

    WritingDaysSync.countDue(read, state) shouldBe true
  }

  it should "wait for a pause rather than count on a keystroke" in {
    val (state, id) = withFile(AppState.initial, Path.of("/notes/one.md"), "one")
    val typed       = edited(state, id, "one two")

    WritingDaysSync.countDue(typed, state) shouldBe false
    WritingDaysSync.pauseDue(typed, state) shouldBe true
  }

  it should "not be taken for a document that has never been saved" in {
    val (state, id) = EditorState.createNewEmptyBuffer(AppState.initial)
    val typed       = edited(state, id, "draft")

    WritingDaysSync.countDue(state, AppState.initial) shouldBe false
    WritingDaysSync.pauseDue(typed, state) shouldBe false
  }

  "A count taken" should "start or move the tally of the document focused when it lands" in {
    val (state, _) = withFile(AppState.initial, Path.of("/notes/one.md"), "one two three")
    val at         = ZonedDateTime.of(2026, 12, 30, 9, 0, 0, 0, ZoneOffset.UTC)

    EffectResult
      .applyIfCurrent(state, EffectResult.WordsCounted(at))
      .persisted
      .writingDays
      .get("/notes/one.md")
      .map(
        _.startWords
      ) shouldBe Some(3)
  }

end WritingDaysSyncSpec
