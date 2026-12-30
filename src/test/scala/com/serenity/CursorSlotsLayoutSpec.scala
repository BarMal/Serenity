package com.serenity

import com.serenity.AboveCursorStackFixtures.*
import com.serenity.keystroke.events.LspEvent
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.SystemEventReducer
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R2: a hover above the cursor's line and completion below it are laid out on their own sides of the line,
  * neither covering the line nor each other.
  */
class CursorSlotsLayoutSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val line = 15

  private def received(event: LspEvent, state: AppState): AppState = SystemEventReducer.reduce(event, state).state

  private val both =
    received(
      LspEvent.LspCompletionReceived(List("map", "flatMap", "filter"), cursorAt(line)),
      received(LspEvent.LspHoverReceived(PeekText, cursorAt(line)), editorWithComment(line))
    )

  private def peekIn(slot: CursorSlot): SurfaceId =
    both.runtime.uiSurfaces
      .find(surface => surface.isFloatingPeek && CursorSlot.of(surface).contains(slot))
      .map(_.id)
      .getOrElse(fail(s"no peek in $slot"))

  "A hover and completion open together" should "sit above and below the cursor's line, apart" in {
    val layout = LayoutEngine.calculateLayout(both, StackViewport)
    val scene  = UiSceneSnapshot.from(both, StackViewport)
    val caretY = MeasuredRows.caretRow(both, layout, PaneId(0), cursorAt(line)).getOrElse(fail("caret not painted"))

    val above = scene.floatingRect(peekIn(CursorSlot.Above)).getOrElse(fail("no hover node"))
    val below = scene.floatingRect(peekIn(CursorSlot.Below)).getOrElse(fail("no completion node"))

    above.bottom should be <= caretY
    below.y should be > caretY
    above.bottom should be <= below.y
  }

  they should "leave the layout free of contract violations" in {
    EditorLayoutContract
      .from(both, StackViewport, LayoutEngine.calculateLayout(both, StackViewport))
      .violations shouldBe empty
  }
