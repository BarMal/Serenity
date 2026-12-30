package com.serenity

import com.serenity.input.FocusedInputTranslator
import com.serenity.keystroke.events.PeekInputEvent
import com.serenity.keystroke.{InputKey, KeyStrokeInfo}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ContextMenuLetterTranslationSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  "A focused context menu" should "keep a typed letter, which chooses by it, where a peek does not" in {
    def focusedOn(content: SurfaceContent): AppState =
      AppState.initial.copy(
        persisted = AppState.initial.persisted.copy(focus = Focus.Surface(SurfaceId("context-menu"))),
        runtime = AppState.initial.runtime.copy(
          uiSurfaces = List(
            UiSurface(
              SurfaceId("context-menu"),
              content,
              SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
            )
          )
        )
      )
    val letter = KeyStrokeInfo(InputKey.Character, Some('s'), Set.empty)
    FocusedInputTranslator
      .forState(focusedOn(SurfaceContent.ContextMenu(ContextMenu("Edit", Focus.EditorPane(PaneId(0)), Nil))))
      .translate(letter) shouldBe PeekInputEvent.Letter('s')
    FocusedInputTranslator.forState(focusedOn(SurfaceContent.QuickInfo("map"))).translate(letter) shouldBe
      PeekInputEvent.OtherInput
  }
