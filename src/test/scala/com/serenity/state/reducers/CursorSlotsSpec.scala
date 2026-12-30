package com.serenity.state.reducers

import com.serenity.AboveCursorStackFixtures.*
import com.serenity.keystroke.events.LspEvent
import com.serenity.rope.Balance
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R2: the cursor has three slots -- above its line, below it, and the end of the line -- each holding one thing
  * at a time. A hover, a definition or references open above the line, completion below it; a new peek replaces only
  * the one in its own slot, and moving the caret clears them all.
  */
class CursorSlotsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val line   = 20
  private val anchor = cursorAt(line)
  private val editor = editorWithComment(line)

  private def received(event: LspEvent, state: AppState): AppState = SystemEventReducer.reduce(event, state).state

  private def hover(text: String, state: AppState): AppState = received(LspEvent.LspHoverReceived(text, anchor), state)

  private def completion(items: List[String], state: AppState): AppState =
    received(LspEvent.LspCompletionReceived(items, anchor), state)

  private def peeks(state: AppState): List[UiSurface] = state.runtime.uiSurfaces.filter(_.isFloatingPeek)

  private def inSlot(state: AppState, slot: CursorSlot): List[SurfaceContent] =
    peeks(state).filter(CursorSlot.of(_).contains(slot)).map(_.content)

  "A cursor slot" should "be read from where a surface floats" in {
    val above = UiSurface(
      SurfaceId("above"),
      SurfaceContent.QuickInfo("a"),
      SurfacePresentation.Floating(Some(anchor), SurfacePlacement.AboveCursor)
    )
    val below = above.copy(presentation = SurfacePresentation.Floating(Some(anchor), SurfacePlacement.BelowCursor))

    CursorSlot.of(above) shouldBe Some(CursorSlot.Above)
    CursorSlot.of(below) shouldBe Some(CursorSlot.Below)
    CursorSlot.of(above.copy(presentation = SurfacePresentation.Docked)) shouldBe None
  }

  "Completion" should "open below the cursor's line" in {
    inSlot(completion(List("map", "flatMap"), editor), CursorSlot.Below) shouldBe
      List(SurfaceContent.QuickInfo("map\nflatMap"))
  }

  it should "leave an open hover above the line" in {
    val both = completion(List("map"), hover("Int", editor))

    inSlot(both, CursorSlot.Above) shouldBe List(SurfaceContent.QuickInfo("Int"))
    inSlot(both, CursorSlot.Below) shouldBe List(SurfaceContent.QuickInfo("map"))
  }

  "A hover" should "leave open completion below the line" in {
    val both = hover("Int", completion(List("map"), editor))

    inSlot(both, CursorSlot.Below) shouldBe List(SurfaceContent.QuickInfo("map"))
    inSlot(both, CursorSlot.Above) shouldBe List(SurfaceContent.QuickInfo("Int"))
  }

  it should "replace an earlier hover, and only it" in {
    val replaced = hover("String", hover("Int", completion(List("map"), editor)))

    inSlot(replaced, CursorSlot.Above) shouldBe List(SurfaceContent.QuickInfo("String"))
    inSlot(replaced, CursorSlot.Below) shouldBe List(SurfaceContent.QuickInfo("map"))
  }

  "A definition" should "open above the line, in the hover's place" in {
    val defined = received(
      LspEvent.LspDefinitionReceived("map", "file:///a.scala", com.serenity.lsp.model.LspPosition(3, 4), anchor),
      hover("Int", editor)
    )

    inSlot(defined, CursorSlot.Above) should matchPattern { case List(SurfaceContent.SymbolDefinition(_, _)) => }
  }

  "Moving the caret" should "clear the peeks in both slots" in {
    val both = completion(List("map"), hover("Int", editor))

    peeks(PeekStateReducer.dismiss(both).state) shouldBe empty
  }

  "The peek" should "be the one shown last, so pinning it docks the newest" in {
    val both = completion(List("map"), hover("Int", editor))

    both.peekSurface.map(_.content) shouldBe Some(SurfaceContent.QuickInfo("map"))
  }

  "Both slots open at once" should "still be a valid state" in {
    val both = completion(List("map"), hover("Int", editor))

    AppStateValidation.validated(both).isRight shouldBe true
  }
