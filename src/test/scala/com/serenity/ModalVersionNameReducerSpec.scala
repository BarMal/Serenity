package com.serenity

import com.serenity.command.VersionHistoryCommands
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, ModalEventReducer}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The "Name this version" prompt (#1208): a name submitted keeps the version of the buffer the prompt was opened for,
  * whichever buffer has focus by then; a blank one keeps nothing.
  */
class ModalVersionNameReducerSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(7)

  private def prompt(input: String): Modal = Modal.TextPrompt(TextPrompt.versionName(bufferId, input))

  private def stateWith(modal: Modal): AppState =
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(focus = Focus.Surface(SurfaceId("version-name"))),
      runtime = AppState.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("version-name"),
            SurfaceContent.ModalWorkflow(modal),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )

  "Submitting a version name" should "keep the named version of the buffer the prompt was opened for, and dismiss" in {
    val result = ModalEventReducer.reduce(ModalType.TextPrompt, Enter, stateWith(prompt("  First draft ")))

    result.state.modalSurface shouldBe None
    result.effects shouldBe List(AppEffect.ExecuteCommand(VersionHistoryCommands.keepNamed(bufferId, "First draft")))
  }

  it should "keep nothing when the name is blank" in {
    val result = ModalEventReducer.reduce(ModalType.TextPrompt, Enter, stateWith(prompt("   ")))

    result.state.modalSurface shouldBe None
    result.effects shouldBe Nil
  }

end ModalVersionNameReducerSpec
