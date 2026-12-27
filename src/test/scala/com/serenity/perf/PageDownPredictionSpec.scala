package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.PageDown
import com.serenity.rope.Balance
import com.serenity.state.components.{ComponentResult, EditorPaneComponent}
import com.serenity.state.models.{AppState, Focus}
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A scene laid out ahead for the page PageDown will show is found only if the state predicted for it has the layout
  * key of the state the state manager commits; anything else the commit changes on the way is a miss.
  */
class PageDownPredictionSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

  "A PageDown predicted at the focused pane" should "lay out as the PageDown the state manager commits" in {
    val ahead        = ObservedWrapAhead()
    val (manager, _) = LaptopFrameBenchmarks.proseStateManager(cursorLine = 100, wrapAhead = ahead.into)
    val before       = manager.getCurrentState.unsafeRunSync()
    ahead.awaitLatest.unsafeRunSync()
    val predicted = predictPageDown(before, manager.renderCaches.wrappedLines)
    manager.applyEvent(PageDown).unsafeRunSync()
    val after = manager.getCurrentState.unsafeRunSync()
    val scene = manager.renderCaches.authoritativeScene

    predicted should not be before
    scene.layoutKeyFor(predicted, LaptopFrameBenchmarks.viewport) shouldBe
      scene.layoutKeyFor(after, LaptopFrameBenchmarks.viewport)
  }

  private def predictPageDown(state: AppState, wrapCache: com.serenity.ui.layout.WrappedLineCache): AppState =
    state.persisted.focus match
      case Focus.EditorPane(paneId) =>
        EditorPaneComponent(paneId, wrapCache).processEvent(PageDown, state) match
          case ComponentResult.ReducerUpdate(result) => result.state
          case other                                 => fail(s"PageDown reduced to $other")
      case other => fail(s"focus is $other, not an editor pane")
