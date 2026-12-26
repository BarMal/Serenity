package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{InsertChar, NewTab, PreviousTab}
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

class BufferCursorTrackingSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  behavior of "Buffer-specific Cursor Position Tracking"

  trait CursorTrackingFixture:
    given com.serenity.rope.Balance = com.serenity.rope.Balance.default
    given LoggerFactory[IO]         = Slf4jFactory.create[IO]
    val logger                      = LoggerFactory[IO].getLogger(using LoggerName("Test"))

    val stateManager = acquire(
      StateManager
        .apply(logger, dictionaryCache = SharedDictionary.default, layoutMeasurerFor = TestMeasure.layoutMeasurerFor)
    )
      .unsafeRunSync()

    val wideTerminal = ViewportSize(400, 24) // Wide enough for multiple panes

  it should "maintain cursor position per buffer when switching between buffers" in new CursorTrackingFixture:
    // Given: Wide terminal and two buffers with different content
    stateManager
      .updateState(state => state.copy(runtime = state.runtime.copy(viewportSize = Some(wideTerminal))))
      .unsafeRunSync()

    // Type some text in first buffer
    stateManager.applyEvent(InsertChar('A')).unsafeRunSync()
    stateManager.applyEvent(InsertChar('B')).unsafeRunSync()
    stateManager.applyEvent(InsertChar('C')).unsafeRunSync()

    val stateAfterFirstBuffer = stateManager.getCurrentState.unsafeRunSync()
    val firstBufferId         = stateAfterFirstBuffer.persisted.bufferOrder.head
    val firstBuffer           = stateAfterFirstBuffer.persisted.buffers(firstBufferId)

    // Should have "ABC" and cursor at position 3
    firstBuffer.document.content.collect() shouldBe "ABC"
    firstBuffer.editing.cursorPositions.head.column shouldBe 3
    firstBuffer.editing.cursorPositions.head.line shouldBe 0

    // Create second buffer and type different content
    stateManager.applyEvent(NewTab).unsafeRunSync()
    stateManager.applyEvent(InsertChar('X')).unsafeRunSync()
    stateManager.applyEvent(InsertChar('Y')).unsafeRunSync()

    val stateAfterSecondBuffer = stateManager.getCurrentState.unsafeRunSync()
    val secondBufferId         = stateAfterSecondBuffer.persisted.bufferOrder.last
    val secondBuffer           = stateAfterSecondBuffer.persisted.buffers(secondBufferId)

    // Should have "XY" and cursor at position 2
    secondBuffer.document.content.collect() shouldBe "XY"
    secondBuffer.editing.cursorPositions.head.column shouldBe 2
    secondBuffer.editing.cursorPositions.head.line shouldBe 0

    // When: Switch back to first buffer
    stateManager.applyEvent(PreviousTab).unsafeRunSync()
    val stateAfterSwitch = stateManager.getCurrentState.unsafeRunSync()

    val firstBufferAfterSwitch  = stateAfterSwitch.persisted.buffers(firstBufferId)
    val secondBufferAfterSwitch = stateAfterSwitch.persisted.buffers(secondBufferId)

    // Then: Both buffers should maintain their cursor positions
    firstBufferAfterSwitch.editing.cursorPositions.head.column shouldBe 3 // Still at end of "ABC"
    firstBufferAfterSwitch.editing.cursorPositions.head.line shouldBe 0
    secondBufferAfterSwitch.editing.cursorPositions.head.column shouldBe 2 // Still at end of "XY"
    secondBufferAfterSwitch.editing.cursorPositions.head.line shouldBe 0

    // And: Content should be preserved
    firstBufferAfterSwitch.document.content.collect() shouldBe "ABC"
    secondBufferAfterSwitch.document.content.collect() shouldBe "XY"

  it should "track viewport position per buffer" in new CursorTrackingFixture:
    // Given: Wide terminal and two buffers
    stateManager
      .updateState(state => state.copy(runtime = state.runtime.copy(viewportSize = Some(wideTerminal))))
      .unsafeRunSync()

    // Add many lines to first buffer to trigger scrolling
    (1 to 30).foreach { i =>
      stateManager.applyEvent(InsertChar('A')).unsafeRunSync()
      stateManager.applyEvent(com.serenity.keystroke.events.NewLine).unsafeRunSync()
    }

    val stateAfterScrolling = stateManager.getCurrentState.unsafeRunSync()
    val firstBufferId       = stateAfterScrolling.persisted.bufferOrder.head

    // Create second buffer (should have default viewport)
    stateManager.applyEvent(NewTab).unsafeRunSync()
    val stateWithSecondBuffer = stateManager.getCurrentState.unsafeRunSync()
    val secondBufferId        = stateWithSecondBuffer.persisted.bufferOrder.last

    // When: Switch back to first buffer
    stateManager.applyEvent(PreviousTab).unsafeRunSync()
    val stateAfterSwitchBack = stateManager.getCurrentState.unsafeRunSync()

    val firstBufferAfterSwitch  = stateAfterSwitchBack.persisted.buffers(firstBufferId)
    val secondBufferAfterSwitch = stateAfterSwitchBack.persisted.buffers(secondBufferId)

    // Then: Each buffer should maintain its viewport
    firstBufferAfterSwitch.viewport.topLine should be > 0 // Should be scrolled
    secondBufferAfterSwitch.viewport.topLine shouldBe 0   // Should be at top

  it should "handle cursor position when adding content to different buffers" in new CursorTrackingFixture:
    // Given: Wide terminal and multiple buffers
    stateManager
      .updateState(state => state.copy(runtime = state.runtime.copy(viewportSize = Some(wideTerminal))))
      .unsafeRunSync()

    // Add content to buffer 0
    stateManager.applyEvent(InsertChar('1')).unsafeRunSync()
    val stateBuffer0 = stateManager.getCurrentState.unsafeRunSync()
    val buffer0Id    = stateBuffer0.persisted.bufferOrder.head

    // Create buffer 1 and add content
    stateManager.applyEvent(NewTab).unsafeRunSync()
    stateManager.applyEvent(InsertChar('2')).unsafeRunSync()
    stateManager.applyEvent(InsertChar('3')).unsafeRunSync()
    val stateBuffer1 = stateManager.getCurrentState.unsafeRunSync()
    val buffer1Id    = stateBuffer1.persisted.bufferOrder.last

    // Create buffer 2 and add content
    stateManager.applyEvent(NewTab).unsafeRunSync()
    stateManager.applyEvent(InsertChar('4')).unsafeRunSync()
    stateManager.applyEvent(InsertChar('5')).unsafeRunSync()
    stateManager.applyEvent(InsertChar('6')).unsafeRunSync()
    val finalState = stateManager.getCurrentState.unsafeRunSync()
    val buffer2Id  = finalState.persisted.bufferOrder.last

    // Then: Each buffer should have the correct content and cursor position
    val buffer0 = finalState.persisted.buffers(buffer0Id)
    val buffer1 = finalState.persisted.buffers(buffer1Id)
    val buffer2 = finalState.persisted.buffers(buffer2Id)

    buffer0.document.content.collect() shouldBe "1"
    buffer0.editing.cursorPositions.head.column shouldBe 1

    buffer1.document.content.collect() shouldBe "23"
    buffer1.editing.cursorPositions.head.column shouldBe 2

    buffer2.document.content.collect() shouldBe "456"
    buffer2.editing.cursorPositions.head.column shouldBe 3

    // When: Navigate back through buffers and verify cursor positions remain
    stateManager.applyEvent(PreviousTab).unsafeRunSync() // Go to buffer 1
    val stateOnBuffer1 = stateManager.getCurrentState.unsafeRunSync()
    stateOnBuffer1.focusedBufferId.get shouldBe buffer1Id

    stateManager.applyEvent(PreviousTab).unsafeRunSync() // Go to buffer 0
    val stateOnBuffer0 = stateManager.getCurrentState.unsafeRunSync()
    stateOnBuffer0.focusedBufferId.get shouldBe buffer0Id

    // Cursor positions should still be preserved
    stateOnBuffer0.persisted.buffers(buffer0Id).editing.cursorPositions.head.column shouldBe 1
    stateOnBuffer1.persisted.buffers(buffer1Id).editing.cursorPositions.head.column shouldBe 2
    stateOnBuffer0.persisted.buffers(buffer2Id).editing.cursorPositions.head.column shouldBe 3
