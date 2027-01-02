package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.*
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.manager.{StateManager, ViewportStateReducer}
import com.serenity.state.models.*
import com.serenity.testkit.{EditingStateFixtures, ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.TextLayoutSnapshot
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

class ScrollingNavigationSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given balance: Balance = Balance(weightBalance = 3, heightBalance = 1, leafChunkSize = 30)

  private def makeStateManager(): StateManager =
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    acquire(
      StateManager
        .apply(logger, dictionaryCache = SharedDictionary.default)(using balance, LoggerFactory[IO])
    )
      .unsafeRunSync()

  behavior of "Scrolling and Navigation in Editor Panes"

  it should "handle vertical scrolling in large files" in {
    val program = for
      sm <- IO.pure(makeStateManager())
      // Given: Large file with many lines
      largeContent <- IO.pure((1 to 1000).map(i => s"Line $i with some content").mkString("\n"))
      bufferId     <- sm.createBuffer(largeContent, None)
      state        <- sm.getCurrentState
      paneId       <- IO.pure(state.persisted.layout.editorPanes.keys.head)
      _            <- sm.setBufferForPane(paneId, bufferId)
      _            <- sm.setCursorPosition(paneId, 0, 0)
      _ <- sm.setViewport(paneId, Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 80))

      // When: Scroll down with Page Down
      _                  <- sm.applyEvent(PageDown)
      afterPageDownState <- sm.getCurrentState

      // When: Scroll down more with Ctrl+End (go to end of file)
      _             <- sm.applyEvent(MoveToEndOfFile)
      afterEndState <- sm.getCurrentState
    yield
      // Then: Viewport should move down after PageDown
      val pane1   = afterPageDownState.persisted.layout.editorPanes(paneId)
      val buffer1 = pane1.bufferId.flatMap(afterPageDownState.persisted.buffers.get).get
      buffer1.viewport.topLine should be > 0

      // Then: Should be at end of file after MoveToEndOfFile
      val pane2   = afterEndState.persisted.layout.editorPanes(paneId)
      val buffer2 = pane2.bufferId.flatMap(afterEndState.persisted.buffers.get).get
      buffer2.editing.cursorPositions.head.line shouldBe 999 // Last line (0-indexed)
      buffer2.viewport.topLine should be >= (1000 - 25)      // Viewport shows last lines

    program.unsafeRunSync()
  }

  it should "handle horizontal scrolling in wide lines" in {
    val program = for
      sm <- IO.pure(makeStateManager())
      // Given: File with very long lines
      wideContent <- IO.pure(
        List(
          "A" * 200, // 200 character line
          "B" * 150,
          "C" * 300
        ).mkString("\n")
      )
      bufferId <- sm.createBuffer(wideContent, None)
      state    <- sm.getCurrentState
      paneId   <- IO.pure(state.persisted.layout.editorPanes.keys.head)
      _        <- sm.setBufferForPane(paneId, bufferId)
      _ <- sm.updateState { current =>
        current.copy(persisted =
          current.persisted.copy(
            config = current.persisted.config.withWordWrap(false),
            buffers = current.persisted.buffers.updated(
              bufferId,
              current.persisted
                .buffers(bufferId)
                .copy(
                  document = current.persisted.buffers(bufferId).document.copy(language = Some(LanguageId.Scala))
                )
            )
          )
        )
      }
      _ <- sm.setCursorPosition(paneId, 0, 150)
      _ <- sm.setViewport(paneId, Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 80))

      // When: Scroll horizontally to bring cursor into view
      _                <- sm.updateState(state => ViewportStateReducer.ensureCursorVisible(paneId, state).state)
      afterScrollState <- sm.getCurrentState
    yield
      // Then: Viewport should scroll horizontally
      val pane   = afterScrollState.persisted.layout.editorPanes(paneId)
      val buffer = pane.bufferId.flatMap(afterScrollState.persisted.buffers.get).get
      buffer.viewport.leftColumn should be >= (150 - 80) // Cursor should be visible

    program.unsafeRunSync()
  }

  it should "use measured horizontal scrolling for proportional markdown lines" in {
    val program = for
      sm <- IO.pure(makeStateManager())
      _ <- sm.updateState(current =>
        current.copy(persisted =
          current.persisted.copy(config = AppConfig.default.withLineNumbers(false).withoutStatusLine)
        )
      )
      bufferId <- sm.createBuffer("iiiiiiiiWW", None)
      state    <- sm.getCurrentState
      paneId   <- IO.pure(state.persisted.layout.editorPanes.keys.head)
      _        <- sm.setBufferForPane(paneId, bufferId)
      _ <- sm.updateState { current =>
        current.copy(persisted =
          current.persisted.copy(
            buffers = current.persisted.buffers.updated(
              bufferId,
              current.persisted
                .buffers(bufferId)
                .copy(
                  document = current.persisted.buffers(bufferId).document.copy(language = Some(LanguageId.Markdown))
                )
            )
          )
        )
      }
      _ <- sm.setViewport(paneId, Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 4))
      _ <- sm.setCursorPosition(paneId, 0, 10)
      _ <- sm.updateState(state => ViewportStateReducer.ensureCursorVisible(paneId, state).state)
      afterScrollState <- sm.getCurrentState
    yield
      val pane   = afterScrollState.persisted.layout.editorPanes(paneId)
      val buffer = pane.bufferId.flatMap(afterScrollState.persisted.buffers.get).get
      buffer.viewport.leftColumn should be < 7
      buffer.viewport.leftColumn should be >= 0

    program.unsafeRunSync()
  }

  it should "use measured horizontal scrolling after deleting a proportional selection" in {
    val program = for
      sm <- IO.pure(makeStateManager())
      _ <- sm.updateState(current =>
        current.copy(persisted =
          current.persisted.copy(config = AppConfig.default.withLineNumbers(false).withoutStatusLine)
        )
      )
      bufferId <- sm.createBuffer("iiiiiiiiWW", None)
      state    <- sm.getCurrentState
      paneId   <- IO.pure(state.persisted.layout.editorPanes.keys.head)
      _        <- sm.setBufferForPane(paneId, bufferId)
      _ <- sm.updateState { current =>
        current.copy(persisted =
          current.persisted.copy(
            buffers = current.persisted.buffers.updated(
              bufferId, {
                val existing = current.persisted.buffers(bufferId)
                existing.copy(
                  document = existing.document.copy(language = Some(LanguageId.Markdown)),
                  viewport = Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 4),
                  editing = EditingStateFixtures(
                    cursors = List(CursorPosition(0, 10)),
                    selection = Some(Selection(CursorPosition(0, 8), CursorPosition(0, 10)))
                  )
                )
              }
            )
          )
        )
      }
      _                <- sm.applyEvent(DeleteBackward)
      afterDeleteState <- sm.getCurrentState
    yield
      val buffer = afterDeleteState.persisted.buffers(bufferId)
      val font = FontLoader.previewTextSpec(
        FontConfig(textFontFamily = "SansSerif", fontSize = 12.0f, enableLigatures = true)
      )
      val expectedLeftColumn = TextLayoutSnapshot.leftColumnForCursorVisibility(
        lineText = buffer.document.content.getLine(0).getOrElse(""),
        cursorColumn = 8,
        visibleWidthPx = TestMeasure.cellMetrics(font).charWidth * 4,
        font = font,
        wrapCache = TestMeasure.wrapCache()
      )

      buffer.document.content.collect() shouldBe "iiiiiiii"
      buffer.editing.cursorPositions.head shouldBe CursorPosition(0, 8)
      buffer.viewport.leftColumn shouldBe expectedLeftColumn

    program.unsafeRunSync()
  }

  it should "handle mouse wheel scrolling" in new ScrollFixture:
    // Given: File with content
    val content  = (1 to 100).map(i => s"Line $i").mkString("\n")
    val bufferId = stateManager.createBuffer(content, None).unsafeRunSync()

    val state  = stateManager.getCurrentState.unsafeRunSync()
    val paneId = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()
    stateManager.setCursorPosition(paneId, 0, 0).unsafeRunSync()
    stateManager
      .setViewport(paneId, Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 80))
      .unsafeRunSync()

    // When: Mouse wheel scroll down (3 lines)
    stateManager.applyEvent(ScrollDown(3)).unsafeRunSync()

    // Then: Viewport should scroll down 3 lines
    val afterScrollDownState = stateManager.getCurrentState.unsafeRunSync()
    val pane1                = afterScrollDownState.persisted.layout.editorPanes(paneId)
    val buffer1              = pane1.bufferId.flatMap(afterScrollDownState.persisted.buffers.get).get
    buffer1.viewport.topLine shouldBe 3

    // When: Mouse wheel scroll up (2 lines)
    stateManager.applyEvent(ScrollUp(2)).unsafeRunSync()

    // Then: Viewport should scroll up
    val afterScrollUpState = stateManager.getCurrentState.unsafeRunSync()
    val pane2              = afterScrollUpState.persisted.layout.editorPanes(paneId)
    val buffer2            = pane2.bufferId.flatMap(afterScrollUpState.persisted.buffers.get).get
    buffer2.viewport.topLine shouldBe 1

  it should "handle goto line functionality" in new ScrollFixture:
    // Given: Large file
    val content  = (1 to 500).map(i => s"Line $i content").mkString("\n")
    val bufferId = stateManager.createBuffer(content, None).unsafeRunSync()

    val state  = stateManager.getCurrentState.unsafeRunSync()
    val paneId = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()
    stateManager.setCursorPosition(paneId, 0, 0).unsafeRunSync()
    stateManager
      .setViewport(paneId, Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 80))
      .unsafeRunSync()

    // When: Open goto line dialog (Ctrl+G)
    stateManager.applyEvent(OpenGotoLine).unsafeRunSync()

    // Then: Modal should be open
    val modalState   = stateManager.getCurrentState.unsafeRunSync()
    val modalSurface = modalState.modalSurface
    modalSurface.map(_.content) shouldBe Some(SurfaceContent.ModalWorkflow(Modal.TextPrompt(TextPrompt.gotoLine(""))))
    modalState.persisted.focus shouldBe Focus.Surface(modalSurface.get.id)

    // When: Type line number
    "250".foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()

    // Then: Should jump to line 250
    val afterGotoState = stateManager.getCurrentState.unsafeRunSync()
    afterGotoState.modalSurface shouldBe None
    val pane   = afterGotoState.persisted.layout.editorPanes(paneId)
    val buffer = pane.bufferId.flatMap(afterGotoState.persisted.buffers.get).get
    buffer.editing.cursorPositions.head.line shouldBe 249 // 0-indexed, so line 250 = index 249
    buffer.viewport.topLine should be >= (249 - 12)       // Center line in viewport
    buffer.viewport.topLine should be <= 249

  it should "handle find and scroll to search results" in {
    // Given: File with searchable content
    val program = for
      sm <- IO.pure(makeStateManager())
      content <- IO.pure(
        (1 to 200)
          .map { i =>
            if i % 50 == 0 then s"Line $i SPECIAL_MARKER content"
            else s"Line $i normal content"
          }
          .mkString("\n")
      )
      bufferId <- sm.createBuffer(content, None)
      state    <- sm.getCurrentState
      paneId   <- IO.pure(state.persisted.layout.editorPanes.keys.head)
      _        <- sm.setBufferForPane(paneId, bufferId)
      _        <- sm.setCursorPosition(paneId, 0, 0)
      _        <- sm.setViewport(paneId, Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 80))

      // When: Open find dialog (Ctrl+F)
      _ <- sm.applyEvent(OpenFind)

      // Type search term
      _ <- "SPECIAL_MARKER".toList.traverse_(char => sm.applyEvent(InsertChar(char)))
      // The debounced find search runs on the lanes' timer fiber, which keeps the clock the manager was built
      // under (the real one), so wait for the effects rather than for time to pass.
      _ <- sm.runtimeLifecycle.awaitEffects

      // Then: Live find scrolls to show the first occurrence (line 50) and leaves the caret where it was
      afterFindState <- sm.getCurrentState
      _ <- IO {
        val pane1   = afterFindState.persisted.layout.editorPanes(paneId)
        val buffer1 = pane1.bufferId.flatMap(afterFindState.persisted.buffers.get).get
        buffer1.editing.cursorPositions.head.line shouldBe 0
        buffer1.viewport.topLine should be >= (49 - 12) // Line 50 (0-indexed 49) is visible
        buffer1.viewport.topLine should be <= 49
      }

      // When: Enter takes the shown occurrence
      _ <- sm.applyEvent(Enter)

      // Then: The caret is on line 50
      afterTakeState <- sm.getCurrentState
      _ <- IO {
        val pane2   = afterTakeState.persisted.layout.editorPanes(paneId)
        val buffer2 = pane2.bufferId.flatMap(afterTakeState.persisted.buffers.get).get
        buffer2.editing.cursorPositions.head.line shouldBe 49
      }

      // When: Find next while the overlay remains open
      _ <- sm.applyEvent(FindNext)

      // Then: Should move to line 100
      afterNextState <- sm.getCurrentState
      _ <- IO {
        val pane3   = afterNextState.persisted.layout.editorPanes(paneId)
        val buffer3 = pane3.bufferId.flatMap(afterNextState.persisted.buffers.get).get
        buffer3.editing.cursorPositions.head.line shouldBe 99
      }

      // When: Find next again
      _ <- sm.applyEvent(FindNext)

      // Then: Should move to line 150
      afterNext2State <- sm.getCurrentState
      _ <- IO {
        val pane4   = afterNext2State.persisted.layout.editorPanes(paneId)
        val buffer4 = pane4.bufferId.flatMap(afterNext2State.persisted.buffers.get).get
        buffer4.editing.cursorPositions.head.line shouldBe 149
      }
    yield ()

    program.unsafeRunSync()
  }

  it should "handle viewport synchronization across split panes" in new ScrollFixture:
    // Given: Same file in multiple panes
    val content  = (1 to 100).map(i => s"Line $i").mkString("\n")
    val bufferId = stateManager.createBuffer(content, None).unsafeRunSync()

    val state = stateManager.getCurrentState.unsafeRunSync()
    val pane1 = state.persisted.layout.editorPanes.keys.head

    // Associate the buffer with the first pane
    stateManager.setBufferForPane(pane1, bufferId).unsafeRunSync()

    // Create split pane with same buffer
    val pane2 = stateManager.splitPaneHorizontal(pane1, Some(bufferId)).unsafeRunSync()

    val defaultViewport = Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 80)
    stateManager.setViewport(pane1, defaultViewport).unsafeRunSync()
    stateManager.setViewport(pane2, defaultViewport).unsafeRunSync() // ← Set buffer viewport correctly
    stateManager.setPaneProperties(pane2, _.copy(syncedScrolling = true)).unsafeRunSync() // ← Only set syncedScrolling

    // When: Scroll in first pane
    stateManager.switchToPane(pane1).unsafeRunSync()
    stateManager.applyEvent(ScrollDown(10)).unsafeRunSync()

    // Then: Both panes should scroll if synchronized
    val afterScrollState = stateManager.getCurrentState.unsafeRunSync()
    val finalPane1       = afterScrollState.persisted.layout.editorPanes(pane1)
    val finalPane2       = afterScrollState.persisted.layout.editorPanes(pane2)
    val finalBuffer1     = finalPane1.bufferId.flatMap(afterScrollState.persisted.buffers.get).get
    val finalBuffer2     = finalPane2.bufferId.flatMap(afterScrollState.persisted.buffers.get).get

    finalBuffer1.viewport.topLine shouldBe 10
    if finalPane2.syncedScrolling then finalBuffer2.viewport.topLine shouldBe 10

  it should "handle minimap scrolling and navigation" in new ScrollFixture:
    // Given: Large file with minimap enabled
    val content  = (1 to 1000).map(i => s"Line $i").mkString("\n")
    val bufferId = stateManager.createBuffer(content, None).unsafeRunSync()

    val state  = stateManager.getCurrentState.unsafeRunSync()
    val paneId = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()
    stateManager.setCursorPosition(paneId, 0, 0).unsafeRunSync()
    stateManager
      .setPaneProperties(
        paneId,
        _.copy(
          viewport = Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 80),
          minimapVisible = true
        )
      )
      .unsafeRunSync()

    // When: Click on minimap (simulate click at 50% down)
    val targetLine = 500 // Middle of file
    stateManager
      .updateState(state => ViewportStateReducer.clickMinimap(paneId, targetLine, state).state)
      .unsafeRunSync()

    // Then: Should scroll to clicked location
    val afterClickState = stateManager.getCurrentState.unsafeRunSync()
    val pane            = afterClickState.persisted.layout.editorPanes(paneId)
    val buffer          = pane.bufferId.flatMap(afterClickState.persisted.buffers.get).get
    buffer.viewport.topLine should be >= (targetLine - 12)
    buffer.viewport.topLine should be <= (targetLine + 12)

  it should "handle edge cases with scrolling bounds" in new ScrollFixture:
    // Given: Small file
    val content  = "Line 1\nLine 2\nLine 3\nLine 4\nLine 5"
    val bufferId = stateManager.createBuffer(content, None).unsafeRunSync()

    val state  = stateManager.getCurrentState.unsafeRunSync()
    val paneId = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()
    stateManager.setCursorPosition(paneId, 0, 0).unsafeRunSync()
    stateManager
      .setViewport(paneId, Viewport(topLine = 0, leftColumn = 0, visibleLines = 25, visibleColumns = 80))
      .unsafeRunSync()

    // When: Try to scroll beyond file bounds
    stateManager.applyEvent(ScrollDown(100)).unsafeRunSync() // Way more than file has

    // Then: Should clamp to file bounds
    val afterScrollState = stateManager.getCurrentState.unsafeRunSync()
    val pane             = afterScrollState.persisted.layout.editorPanes(paneId)
    val buffer           = pane.bufferId.flatMap(afterScrollState.persisted.buffers.get).get
    buffer.viewport.topLine shouldBe 0 // Can't scroll down in small file

    // When: Try to scroll up beyond beginning
    stateManager.applyEvent(ScrollUp(100)).unsafeRunSync()

    // Then: Should stay at beginning
    val afterScrollUpState = stateManager.getCurrentState.unsafeRunSync()
    val pane2              = afterScrollUpState.persisted.layout.editorPanes(paneId)
    val buffer2            = pane2.bufferId.flatMap(afterScrollUpState.persisted.buffers.get).get
    buffer2.viewport.topLine shouldBe 0

  trait ScrollFixture:

    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))

    val stateManager: StateManager = acquire(
      StateManager
        .apply(logger, dictionaryCache = SharedDictionary.default)(using
          com.serenity.rope.Balance.default,
          LoggerFactory[IO]
        )
    )
      .unsafeRunSync()
