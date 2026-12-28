package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.NewTab
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

class TabCreationBehaviorSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  behavior of "Tab creation behavior"

  it should "create a new buffer without adding panes in a narrow viewport" in {
    given com.serenity.rope.Balance = com.serenity.rope.Balance.default
    given LoggerFactory[IO]         = Slf4jFactory.create[IO]
    val logger                      = LoggerFactory[IO].getLogger(using LoggerName("TabCreationBehaviorSpec"))
    val stateManager = acquire(
      StateManager
        .apply(logger, dictionaryCache = SharedDictionary.default, layoutMeasurerFor = TestMeasure.layoutMeasurerFor)
    )
      .unsafeRunSync()

    stateManager
      .updateState(state => state.copy(runtime = state.runtime.copy(viewportSize = Some(ViewportSize(80, 24)))))
      .unsafeRunSync()

    val initialState = stateManager.getCurrentState.unsafeRunSync()
    val initialPanes = initialState.persisted.layout.editorPanes

    stateManager.applyEvent(NewTab).unsafeRunSync()
    val stateAfterNewTab = stateManager.getCurrentState.unsafeRunSync()

    val currentBufferId = BufferId(0)
    val nextBuffer      = stateAfterNewTab.nextBufferInOrder(currentBufferId)
    val prevBuffer      = stateAfterNewTab.previousBufferInOrder(currentBufferId)
    val focusedBufferId = stateAfterNewTab.focusedBufferId.getOrElse(fail("expected a focused buffer"))

    stateAfterNewTab.persisted.buffers.size shouldBe initialState.persisted.buffers.size + 1
    stateAfterNewTab.persisted.bufferOrder should contain theSameElementsAs stateAfterNewTab.persisted.buffers.keys
    stateAfterNewTab.persisted.layout.editorPanes.keySet shouldBe initialPanes.keySet
    stateAfterNewTab.focusedBufferId shouldBe stateAfterNewTab.persisted.bufferOrder.lastOption
    stateAfterNewTab.persisted.layout.editorPanes.values.flatMap(_.bufferId).toSet should contain(focusedBufferId)
    stateAfterNewTab.persisted.layout.activeEditorPaneId.map(paneId => Focus.EditorPane(paneId)) shouldBe Some(
      stateAfterNewTab.persisted.focus
    )
    nextBuffer shouldBe stateAfterNewTab.persisted.bufferOrder.lift(1)
    prevBuffer shouldBe stateAfterNewTab.persisted.bufferOrder.lastOption
  }
