package com.serenity.state.manager

import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1: the readout appears once the caret has rested, is gone the moment it moves or the text changes -- so
  * typing always wins -- and steps aside while anything else is open at the cursor.
  */
class CursorReadoutRestSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def editing(cursor: CursorPosition, enabled: Boolean = true): AppState =
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(AppState.initial)
    val fresh              = Buffer.fromString(bufferId, "# Arrival\none two\n")
    val buffer = fresh.copy(
      document = fresh.document.copy(language = Some(LanguageId.Markdown)),
      editing = EditingState(List(cursor))
    )
    val state = EditorState.rebalancePanes(
      opened.copy(persisted =
        opened.persisted.copy(
          buffers = opened.persisted.buffers.updated(bufferId, buffer),
          config = opened.persisted.config.withReadoutEnabled(enabled)
        )
      ),
      Some(bufferId)
    )
    state

  private def moved(state: AppState, to: CursorPosition): AppState =
    val buffer = state.activeBuffer.getOrElse(fail("no buffer"))
    state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updated(buffer.id, buffer.copy(editing = EditingState(List(to))))
      )
    )

  private def rested(state: AppState): AppState =
    CursorReadoutRest.withReadout(state, CursorReadoutRest.readoutFor(state).getOrElse(fail("nothing to read out")))

  "A rest" should "be due when the caret moves" in {
    val before = editing(CursorPosition(1, 0))

    CursorReadoutRest.restDue(moved(before, CursorPosition(1, 3)), before) shouldBe true
  }

  it should "not be due when nothing about the caret changed" in {
    val state = editing(CursorPosition(1, 0))

    CursorReadoutRest.restDue(state, state) shouldBe false
  }

  it should "never be due while the readout is turned off" in {
    val before = editing(CursorPosition(1, 0), enabled = false)

    CursorReadoutRest.restDue(moved(before, CursorPosition(1, 3)), before) shouldBe false
  }

  "The readout" should "show what was read out where the caret rests" in {
    CursorReadoutRest.shown(rested(editing(CursorPosition(1, 0)))).map(_.text) shouldBe Some("Arrival")
  }

  it should "be gone the moment the caret moves, before any new rest" in {
    CursorReadoutRest.shown(moved(rested(editing(CursorPosition(1, 0))), CursorPosition(1, 3))) shouldBe None
  }

  it should "step aside while a surface is open at the cursor" in {
    val state               = rested(editing(CursorPosition(1, 0)))
    val (withId, surfaceId) = state.allocateSurfaceId
    val peek = UiSurface(
      surfaceId,
      SurfaceContent.QuickInfo("x"),
      SurfacePresentation.Floating(Some(CursorPosition(1, 0)), SurfacePlacement.AboveCursor)
    )

    CursorReadoutRest.shown(withId.copy(runtime = withId.runtime.copy(uiSurfaces = List(peek)))) shouldBe None
  }

  it should "not be kept from a read that finished after the caret moved on" in {
    val state   = editing(CursorPosition(1, 0))
    val readout = CursorReadoutRest.readoutFor(state).getOrElse(fail("nothing to read out"))

    CursorReadoutRest.withReadout(moved(state, CursorPosition(1, 3)), readout).runtime.cursorReadout shouldBe None
  }
