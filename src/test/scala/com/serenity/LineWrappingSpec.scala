package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.traverse.*
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.manager.CursorViewport
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{ActivePane, ReleasesStateManagers, TestMeasure}
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** TDD tests for automatic line wrapping functionality.
  *
  * Requirements:
  *   1. Text wraps visually within panel boundaries
  *   2. Raw buffer content remains unchanged (no artificial line breaks)
  *   3. Wrapped lines are navigable seamlessly
  *   4. Viewport dynamically sizes based on terminal size
  *   5. Implementation is immutable and functional
  */
class LineWrappingSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance(weightBalance = 3, heightBalance = 1, leafChunkSize = 30)

  behavior of "Visual Line Wrapping"

  it should "wrap long single line text within panel width while preserving buffer content" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]

    val program = for
      logger       <- IO.pure(LoggerFactory[IO].getLogger(using LoggerName("Test")))
      stateManager <- acquire(warmStateManager(logger))

      bufferId <- stateManager.createBuffer("", None)
      state    <- stateManager.getCurrentState
      paneId = state.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, bufferId)

      // Get panel width for wrapping calculations
      currentState <- stateManager.getCurrentState
      layout     = LayoutEngine.calculateLayout(currentState, ViewportSize(80, 24))
      panelWidth = layout.editorPanelRect.width

      // Create text longer than panel width but shorter than 2 lines
      longText     = "The quick brown fox jumps over the lazy dog and continues running through the forest."
      insertEvents = longText.map(char => InsertChar(char)).toList
      _ <- insertEvents.traverse(event => stateManager.applyEvent(event))

      finalState <- stateManager.getCurrentState
      buffer = finalState.persisted.buffers(bufferId)
      pane   = finalState.persisted.layout.editorPanes(paneId)
    yield
      // Buffer content should be exactly the original text (no artificial line breaks)
      buffer.document.content.collect() shouldBe longText
      buffer.document.content.lineCount shouldBe 1

      // Text should require wrapping
      longText.length should be > panelWidth

      // Visual representation should calculate wrapped lines
      val visualLines = calculateVisualLines(longText, panelWidth)
      visualLines.length should be > 1
      visualLines.map(_.length).foreach(_ should be <= panelWidth)

    program.unsafeRunSync()
  }

  it should "handle cursor navigation across wrapped visual lines" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    val layout     = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width

    // Create text that wraps to exactly 2 visual lines
    val firstLineText  = "a" * (panelWidth - 1) // One character short of wrapping
    val secondLineText = "bcdefg"               // This will wrap to second visual line
    val combinedText   = firstLineText + secondLineText

    combinedText.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    val midState = stateManager.getCurrentState.unsafeRunSync()
    val buffer   = midState.persisted.buffers(bufferId)
    val cursor   = buffer.editing.cursorPositions.head

    // Buffer should be single line
    buffer.document.content.lineCount shouldBe 1
    cursor.line shouldBe 0
    cursor.column shouldBe combinedText.length

    // Navigate to middle of first visual line
    val targetColumn = panelWidth / 2
    // Move to start, then right to target position
    // Reset with MoveToStartOfFile, not MoveToStart/Home: with wrap and visual-line-navigation on (both default),
    // Home now lands on the current *visual* row's own start rather than column 0 once the cursor is past the first
    // visual row of a wrapped line -- exactly the behaviour "Visual Line Home/End Navigation" below covers. This
    // reset only wants an unconditional jump to the true start of the buffer.
    stateManager.applyEvent(MoveToStartOfFile).unsafeRunSync()
    for _ <- 0 until targetColumn do stateManager.applyEvent(MoveRight).unsafeRunSync()

    val navState  = stateManager.getCurrentState.unsafeRunSync()
    val navBuffer = navState.persisted.buffers(bufferId)
    val navCursor = navBuffer.editing.cursorPositions.head

    navCursor.line shouldBe 0
    navCursor.column shouldBe targetColumn

    // Calculate visual line position
    val visualLineInfo = calculateVisualLinePosition(targetColumn, panelWidth)
    visualLineInfo.visualLine shouldBe 0
    visualLineInfo.visualColumn shouldBe targetColumn
  }

  it should "adjust viewport size dynamically based on terminal size changes" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    // Test different terminal sizes
    val smallTerminal = ViewportSize(40, 12)
    val largeTerminal = ViewportSize(120, 30)

    val smallLayout = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), smallTerminal)
    val largeLayout = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), largeTerminal)

    val smallPanelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), smallLayout).width
    val largePanelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), largeLayout).width

    // Larger terminal should provide more panel width
    largePanelWidth should be > smallPanelWidth

    // Test text wrapping behavior with different panel widths
    val testText = "This is a moderately long sentence that might wrap differently based on panel width."

    val smallVisualLines = calculateVisualLines(testText, smallPanelWidth)
    val largeVisualLines = calculateVisualLines(testText, largePanelWidth)

    // Same text should require fewer visual lines on larger panel
    largeVisualLines.length should be <= smallVisualLines.length

    info(
      s"Small terminal (${smallTerminal.width}x${smallTerminal.height}): panel width $smallPanelWidth, visual lines ${smallVisualLines.length}"
    )
    info(
      s"Large terminal (${largeTerminal.width}x${largeTerminal.height}): panel width $largePanelWidth, visual lines ${largeVisualLines.length}"
    )
  }

  it should "handle multiple paragraphs with wrapped lines correctly" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    val layout     = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width

    // Create multiple paragraphs
    val paragraph1 =
      "This is the first paragraph with enough text to require wrapping across multiple visual lines within the editor panel."
    val paragraph2 =
      "This is the second paragraph, also long enough to wrap, demonstrating multi-paragraph visual wrapping behavior."

    // Insert first paragraph
    paragraph1.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    // Add newline (real line break)
    stateManager.applyEvent(NewLine).unsafeRunSync()

    // Insert second paragraph
    paragraph2.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    val finalState = stateManager.getCurrentState.unsafeRunSync()
    val buffer     = finalState.persisted.buffers(bufferId)

    // Buffer should have 2 real lines (separated by actual newline)
    buffer.document.content.lineCount shouldBe 2
    buffer.document.content.collect().count(_ == '\n') shouldBe 1

    // Each paragraph should wrap into multiple visual lines
    val para1VisualLines = calculateVisualLines(paragraph1, panelWidth)
    val para2VisualLines = calculateVisualLines(paragraph2, panelWidth)

    para1VisualLines.length should be > 1
    para2VisualLines.length should be > 1

    // Total visual lines should be sum of wrapped lines from both paragraphs
    val totalVisualLines = para1VisualLines.length + para2VisualLines.length
    totalVisualLines should be > 2
  }

  it should "scroll viewport to keep cursor visible when navigating wrapped lines" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    val layout      = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth  = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width
    val panelHeight = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).height

    // Create enough content to exceed panel height when wrapped
    val longSentence = "x" * (panelWidth + 10) // Wraps to 2 visual lines
    val totalLines   = panelHeight + 5         // More content than can fit in panel

    for _ <- 0 until totalLines do
      longSentence.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
      stateManager.applyEvent(NewLine).unsafeRunSync()

    val finalState  = stateManager.getCurrentState.unsafeRunSync()
    val finalPane   = finalState.persisted.layout.editorPanes(paneId)
    val finalBuffer = finalPane.bufferId.flatMap(finalState.persisted.buffers.get).get
    val cursor      = finalBuffer.editing.cursorPositions.head
    val viewport    = finalBuffer.viewport

    // Cursor should be at end of content
    cursor.line shouldBe totalLines
    cursor.column shouldBe 0 // At start of empty line after last newline

    // Viewport should have scrolled to keep cursor visible
    val totalVisualLines = totalLines * 2 // Each line wraps to 2 visual lines
    if totalVisualLines > panelHeight then viewport.topLine should be > 0

    // Cursor should be visible within viewport
    cursor.line should be >= viewport.topLine
    // The rows the pane draws of the buffer's own font, which are shorter than the code grid's.
    cursor.line should be <
      (viewport.topLine + CursorViewport.rowsThatFit(
        finalBuffer,
        finalState,
        com.serenity.testkit.TestMeasure.layoutMemos()
      ))
  }

  it should "dynamically update viewport dimensions based on terminal size" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("test content", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    // Test different terminal sizes and their effect on viewport
    val smallTerminal = ViewportSize(60, 20)
    val largeTerminal = ViewportSize(120, 40)

    val currentState = stateManager.getCurrentState.unsafeRunSync()

    val smallLayout = LayoutEngine.calculateLayout(currentState, smallTerminal)
    val largeLayout = LayoutEngine.calculateLayout(currentState, largeTerminal)

    // Verify that different terminal sizes produce different panel sizes
    val smallPanelRect = ActivePane.textRect(currentState, smallLayout)
    val largePanelRect = ActivePane.textRect(currentState, largeLayout)

    smallPanelRect.width should be < largePanelRect.width
    smallPanelRect.height should be < largePanelRect.height

    // Test viewport dimension updates
    val initialPane   = currentState.persisted.layout.editorPanes(paneId)
    val smallViewport = LayoutEngine.updateViewportDimensions(initialPane.viewport, smallPanelRect)
    val largeViewport = LayoutEngine.updateViewportDimensions(initialPane.viewport, largePanelRect)

    // Verify viewport dimensions match panel dimensions
    smallViewport.visibleColumns shouldBe smallPanelRect.width
    smallViewport.visibleLines shouldBe smallPanelRect.height
    largeViewport.visibleColumns shouldBe largePanelRect.width
    largeViewport.visibleLines shouldBe largePanelRect.height

    // Verify dynamic sizing works
    largeViewport.visibleColumns should be > smallViewport.visibleColumns
    largeViewport.visibleLines should be > smallViewport.visibleLines

    info(
      s"Small terminal: panel ${smallPanelRect.width}x${smallPanelRect.height}, viewport ${smallViewport.visibleColumns}x${smallViewport.visibleLines}"
    )
    info(
      s"Large terminal: panel ${largePanelRect.width}x${largePanelRect.height}, viewport ${largeViewport.visibleColumns}x${largeViewport.visibleLines}"
    )
  }

  it should "preserve exact cursor position during window resize operations" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    // Insert test content
    val testContent =
      "The quick brown fox jumps over the lazy dog. This text will wrap differently based on window size."
    testContent.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    // Position cursor in middle of content
    val targetPosition = testContent.length / 2
    // Move to start, then right to target position
    // Reset with MoveToStartOfFile, not MoveToStart/Home: with wrap and visual-line-navigation on (both default),
    // Home now lands on the current *visual* row's own start rather than column 0 once the cursor is past the first
    // visual row of a wrapped line -- exactly the behaviour "Visual Line Home/End Navigation" below covers. This
    // reset only wants an unconditional jump to the true start of the buffer.
    stateManager.applyEvent(MoveToStartOfFile).unsafeRunSync()
    for _ <- 0 until targetPosition do stateManager.applyEvent(MoveRight).unsafeRunSync()

    val beforeState  = stateManager.getCurrentState.unsafeRunSync()
    val beforePane   = beforeState.persisted.layout.editorPanes(paneId)
    val beforeBuffer = beforePane.bufferId.flatMap(beforeState.persisted.buffers.get).get
    val beforeCursor = beforeBuffer.editing.cursorPositions.head

    // Simulate window resize by recalculating layouts with different terminal sizes
    val smallLayout = LayoutEngine.calculateLayout(beforeState, ViewportSize(50, 20))
    val largeLayout = LayoutEngine.calculateLayout(beforeState, ViewportSize(100, 30))

    // Cursor position in buffer coordinates should remain unchanged
    beforeCursor.line shouldBe 0
    beforeCursor.column shouldBe targetPosition

    // But visual representation should adapt to new panel widths
    val smallPanelWidth = ActivePane.textRect(beforeState, smallLayout).width
    val largePanelWidth = ActivePane.textRect(beforeState, largeLayout).width

    val smallVisualPos = calculateVisualLinePosition(targetPosition, smallPanelWidth)
    val largeVisualPos = calculateVisualLinePosition(targetPosition, largePanelWidth)

    // Same buffer position maps to different visual positions
    if smallPanelWidth != largePanelWidth then
      (smallVisualPos.visualLine != largeVisualPos.visualLine) ||
      (smallVisualPos.visualColumn != largeVisualPos.visualColumn) shouldBe true
  }

  behavior of "Visual Line Navigation"

  it should "step one visual row at a time deep inside a paragraph far longer than a screenful" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val paneId   = stateManager.getCurrentState.unsafeRunSync().persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    val layout     = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width

    // One prose paragraph as a single logical line, wrapping into many more visual rows than any navigation window
    // budget. A cursor this far into it used to fall outside the geometry the reducer navigates by, dropping Up/Down
    // to a naive char-grid step instead of the wrapped row the reader actually sees.
    val paragraph = "w" * (panelWidth * 60)
    stateManager.updateBuffer(bufferId, paragraph).unsafeRunSync()
    val startColumn = panelWidth * 30
    stateManager
      .updateState { s =>
        val buffer = s.persisted.buffers(bufferId)
        s.copy(persisted =
          s.persisted.copy(buffers =
            s.persisted.buffers.updated(
              bufferId,
              buffer.copy(editing = EditingState(List(CursorPosition(0, startColumn))))
            )
          )
        )
      }
      .unsafeRunSync()

    def cursor: CursorPosition =
      stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId).editing.cursorPositions.head

    // The contract is the row the reader sees: whatever the full-document layout says sits below the cursor, measured
    // exactly as the renderer measures it -- not the char-grid step (`+ panelWidth`) the missing-geometry fallback
    // would have produced.
    val startCursor = CursorPosition(0, startColumn)
    val startState  = stateManager.getCurrentState.unsafeRunSync()
    val startBuffer = startState.persisted.buffers(bufferId)
    val font = com.serenity.ui.fonts.FontLoader.previewSpecForRole(
      startState.persisted.config.editorConfig.fontConfig,
      startBuffer.typographyRole
    )
    val snapshot = TextLayoutSnapshot.fromBuffer(
      startBuffer.copy(viewport =
        startBuffer.viewport.copy(leftColumn = 0, topLine = 0, topVisualLine = 0, visibleLines = paragraph.length)
      ),
      TextLayoutSnapshot
        .gridWrapWidthPx(panelWidth, startState.persisted.config.editorConfig.fontConfig, TestMeasure.layoutMemos()),
      font,
      wordWrapEnabled = true,
      wrapCache = TestMeasure.wrapCache()
    )
    val preferredXPx = snapshot.xPxForCursor(startCursor).getOrElse(fail("missing caret x"))
    val expectedDown =
      snapshot.moveVertical(startCursor, direction = 1, preferredXPx).getOrElse(fail("missing row below"))
    expectedDown.line shouldBe 0
    expectedDown.column should be > startColumn

    stateManager.applyEvent(MoveDown).unsafeRunSync()
    cursor shouldBe expectedDown

    stateManager.applyEvent(MoveUp).unsafeRunSync()
    cursor shouldBe startCursor
  }

  it should "navigate up and down through visual lines correctly" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    val layout     = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width

    // Create text that wraps to exactly 2 visual lines
    val firstVisualLine  = "a" * panelWidth
    val secondVisualLine = "bcdef"
    val longLine         = firstVisualLine + secondVisualLine

    longLine.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    // Position cursor within the second visual line, preserving a non-zero visual column
    // Reset with MoveToStartOfFile, not MoveToStart/Home: with wrap and visual-line-navigation on (both default),
    // Home now lands on the current *visual* row's own start rather than column 0 once the cursor is past the first
    // visual row of a wrapped line -- exactly the behaviour "Visual Line Home/End Navigation" below covers. This
    // reset only wants an unconditional jump to the true start of the buffer.
    stateManager.applyEvent(MoveToStartOfFile).unsafeRunSync()
    val targetColumn = panelWidth + 2
    for _ <- 0 until targetColumn do stateManager.applyEvent(MoveRight).unsafeRunSync()

    val beforeNavState = stateManager.getCurrentState.unsafeRunSync()
    val beforePane     = beforeNavState.persisted.layout.editorPanes(paneId)
    val beforeBuffer   = beforePane.bufferId.flatMap(beforeNavState.persisted.buffers.get).get
    val beforeCursor   = beforeBuffer.editing.cursorPositions.head
    beforeCursor.column shouldBe targetColumn

    // Move up should go to the same visual column in the first visual line
    stateManager.applyEvent(MoveUp).unsafeRunSync()
    val afterUpState  = stateManager.getCurrentState.unsafeRunSync()
    val afterUpPane   = afterUpState.persisted.layout.editorPanes(paneId)
    val afterUpBuffer = afterUpPane.bufferId.flatMap(afterUpState.persisted.buffers.get).get
    val afterUpCursor = afterUpBuffer.editing.cursorPositions.head

    info(s"Panel width: $panelWidth")
    info(s"Before navigation: line=${beforeCursor.line}, column=${beforeCursor.column}")
    info(s"After move up: line=${afterUpCursor.line}, column=${afterUpCursor.column}")

    val font = com.serenity.ui.fonts.FontLoader.previewSpecForRole(
      beforeNavState.persisted.config.editorConfig.fontConfig,
      beforeBuffer.typographyRole
    )
    val snapshot = TextLayoutSnapshot.fromBuffer(
      beforeBuffer.copy(viewport = beforeBuffer.viewport.copy(leftColumn = 0, topVisualLine = 0)),
      panelWidth * TestMeasure.cellMetrics(font).charWidth,
      font,
      wordWrapEnabled = beforeNavState.persisted.config.surfaceConfig.wordWrapEnabled,
      wrapCache = TestMeasure.wrapCache()
    )
    val preferredXPx    = snapshot.xPxForCursor(beforeCursor).getOrElse(fail("missing caret x"))
    val fallbackAfterUp = beforeCursor.copy(column = beforeCursor.column % panelWidth)
    val expectedAfterUp =
      snapshot.moveVertical(beforeCursor, direction = -1, preferredXPx).getOrElse(fallbackAfterUp)

    afterUpCursor shouldBe expectedAfterUp

    // Move down should return to second visual line
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    val afterDownState  = stateManager.getCurrentState.unsafeRunSync()
    val afterDownPane   = afterDownState.persisted.layout.editorPanes(paneId)
    val afterDownBuffer = afterDownPane.bufferId.flatMap(afterDownState.persisted.buffers.get).get
    val afterDownCursor = afterDownBuffer.editing.cursorPositions.head

    info(s"After move down: line=${afterDownCursor.line}, column=${afterDownCursor.column}")

    afterDownCursor shouldBe beforeCursor
  }

  it should "jump straight to the previous logical line instead of stepping through visual rows when visual-line navigation is disabled" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()
    stateManager
      .updateState(s =>
        s.copy(persisted = s.persisted.copy(config = s.persisted.config.withVisualLineCursorNavigation(false)))
      )
      .unsafeRunSync()

    val layout     = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width

    // Two logical lines, each wrapping to 2 visual rows -- with visual-line navigation on (the existing "navigate
    // across multiple buffer lines" test above), a single MoveUp from the end of line 1 only advances one visual row
    // and stays on line 1. Word wrap itself is still on throughout; only visualLineCursorNavigation differs.
    val firstLine = "x" * (panelWidth + 5)
    firstLine.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(NewLine).unsafeRunSync()
    val secondLine = "y" * (panelWidth + 3)
    secondLine.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    val beforeState  = stateManager.getCurrentState.unsafeRunSync()
    val beforePane   = beforeState.persisted.layout.editorPanes(paneId)
    val beforeBuffer = beforePane.bufferId.flatMap(beforeState.persisted.buffers.get).get
    beforeBuffer.editing.cursorPositions.head.line shouldBe 1

    stateManager.applyEvent(MoveUp).unsafeRunSync()
    val afterUpState  = stateManager.getCurrentState.unsafeRunSync()
    val afterUpPane   = afterUpState.persisted.layout.editorPanes(paneId)
    val afterUpBuffer = afterUpPane.bufferId.flatMap(afterUpState.persisted.buffers.get).get
    afterUpBuffer.editing.cursorPositions.head.line shouldBe 0
  }

  it should "navigate across multiple buffer lines with wrapped content" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    val layout     = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width

    // Create first buffer line that wraps
    val firstLine = "x" * (panelWidth + 5) // Wraps to 2 visual lines
    firstLine.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    // Add a real newline
    stateManager.applyEvent(NewLine).unsafeRunSync()

    // Create second buffer line that also wraps
    val secondLine = "y" * (panelWidth + 3) // Wraps to 2 visual lines
    secondLine.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    val finalState = stateManager.getCurrentState.unsafeRunSync()
    val buffer     = finalState.persisted.buffers(bufferId)

    // Verify we have 2 buffer lines
    buffer.document.content.lineCount shouldBe 2

    // Position cursor at end of content
    val endPane   = finalState.persisted.layout.editorPanes(paneId)
    val endBuffer = endPane.bufferId.flatMap(finalState.persisted.buffers.get).get
    val endCursor = endBuffer.editing.cursorPositions.head
    endCursor.line shouldBe 1 // Second buffer line
    endCursor.column shouldBe secondLine.length

    // Test navigation through visual lines
    val initialPosition = (endCursor.line, endCursor.column)

    // Move up through visual lines back to beginning using functional approach
    def moveUpAndCollect(state: AppState, moves: Int, positions: List[(Int, Int)]): List[(Int, Int)] =
      if moves >= 10 then positions // Safety limit
      else
        stateManager.applyEvent(MoveUp).unsafeRunSync()
        val newState     = stateManager.getCurrentState.unsafeRunSync()
        val pane         = newState.persisted.layout.editorPanes(paneId)
        val buffer       = pane.bufferId.flatMap(newState.persisted.buffers.get).get
        val cursor       = buffer.editing.cursorPositions.head
        val newPosition  = (cursor.line, cursor.column)
        val newPositions = positions :+ newPosition

        if cursor.line == 0 && cursor.column == 0 then newPositions // Break condition
        else moveUpAndCollect(newState, moves + 1, newPositions)

    val positions = moveUpAndCollect(finalState, 0, List(initialPosition))

    positions.length should be >= 3
    positions.head shouldBe initialPosition
    positions.exists(_._1 == 1) shouldBe true
    positions.exists(_._1 == 0) shouldBe true

    // Final position should be at start
    val afterMoveState = stateManager.getCurrentState.unsafeRunSync()
    val finalPane      = afterMoveState.persisted.layout.editorPanes(paneId)
    val finalBuffer    = finalPane.bufferId.flatMap(afterMoveState.persisted.buffers.get).get
    val finalCursor    = finalBuffer.editing.cursorPositions.head
    finalCursor.line shouldBe 0
    finalCursor.column shouldBe 0
  }

  behavior of "Visual Line Home/End Navigation"

  it should "move Home/End to the current visual row's own bounds when visual-line navigation is enabled" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    val layout     = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width

    // One logical line wrapping to three visual rows, each broken at a space -- word-boundary wrapping (see
    // `TextLayoutSnapshot.wordBoundarySegmentLength`) never breaks mid-word, so an unbroken run longer than
    // `panelWidth` (as other fixtures in this file use) stays on a single visual row; a trailing word after a space
    // is what actually forces a wrap. Three rows (rather than two) lets this test land on the *middle* row, where
    // both the visual start and the visual end genuinely differ from the logical line's start (0) and end. Built
    // from "M" (the character `CellMetrics.fromFont` measures its own cell width from): a narrower character could
    // measure under the nominal per-column pixel budget under a proportional font and never wrap at the column count
    // this arithmetic expects.
    val word     = "M" * (panelWidth - 3)
    val lastWord = "MMMMM"
    val longLine = List.fill(2)(word).mkString(" ") + " " + lastWord
    longLine.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    val stateAfterTyping = stateManager.getCurrentState.unsafeRunSync()
    val geometry = com.serenity.state.manager.EditorGeometryProducer
      .forPane(stateAfterTyping, paneId, wrapCache = com.serenity.testkit.TestMeasure.wrapCache())
      .getOrElse(fail("expected geometry for pane"))
    geometry.navigation.visualLines.size should be >= 3
    val middleRow = geometry.navigation.visualLines(1)

    // Position the cursor within the middle visual row, at a non-boundary column.
    stateManager.applyEvent(MoveToStartOfFile).unsafeRunSync()
    val targetColumn = middleRow.startColumn + 2
    for _ <- 0 until targetColumn do stateManager.applyEvent(MoveRight).unsafeRunSync()
    val beforeCursor =
      stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId).editing.cursorPositions.head
    beforeCursor.column shouldBe targetColumn

    // Home lands on the middle visual row's own start column, not the logical line's column 0.
    stateManager.applyEvent(MoveToStart).unsafeRunSync()
    val afterHomeCursor =
      stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId).editing.cursorPositions.head
    afterHomeCursor.line shouldBe 0
    afterHomeCursor.column shouldBe middleRow.startColumn
    middleRow.startColumn should be > 0

    // From there, End lands on that same visual row's own end column, not the logical line's true end.
    stateManager.applyEvent(MoveToEnd).unsafeRunSync()
    val afterEndCursor =
      stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId).editing.cursorPositions.head
    afterEndCursor.line shouldBe 0
    afterEndCursor.column shouldBe middleRow.endColumn
    middleRow.endColumn should be < longLine.length
  }

  it should "still move Home/End to the logical line's bounds when visual-line navigation is disabled" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(warmStateManager(logger)(using com.serenity.rope.Balance.default, LoggerFactory[IO]))
      .unsafeRunSync()

    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()
    stateManager
      .updateState(s =>
        s.copy(persisted = s.persisted.copy(config = s.persisted.config.withVisualLineCursorNavigation(false)))
      )
      .unsafeRunSync()

    val layout     = LayoutEngine.calculateLayout(stateManager.getCurrentState.unsafeRunSync(), ViewportSize(80, 24))
    val panelWidth = ActivePane.textRect(stateManager.getCurrentState.unsafeRunSync(), layout).width

    val firstVisualLine  = "a" * panelWidth
    val secondVisualLine = "bcdef"
    val longLine         = firstVisualLine + secondVisualLine
    longLine.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    stateManager.applyEvent(MoveToStartOfFile).unsafeRunSync()
    val targetColumn = panelWidth + 2
    for _ <- 0 until targetColumn do stateManager.applyEvent(MoveRight).unsafeRunSync()

    stateManager.applyEvent(MoveToStart).unsafeRunSync()
    val afterHomeState  = stateManager.getCurrentState.unsafeRunSync()
    val afterHomeCursor = afterHomeState.persisted.buffers(bufferId).editing.cursorPositions.head
    afterHomeCursor.line shouldBe 0
    afterHomeCursor.column shouldBe 0

    stateManager.applyEvent(MoveToEnd).unsafeRunSync()
    val afterEndState  = stateManager.getCurrentState.unsafeRunSync()
    val afterEndCursor = afterEndState.persisted.buffers(bufferId).editing.cursorPositions.head
    afterEndCursor.line shouldBe 0
    afterEndCursor.column shouldBe longLine.length
  }

  // Helper functions for testing visual line wrapping logic
  private def calculateVisualLines(text: String, panelWidth: Int): List[String] =
    if text.isEmpty || panelWidth <= 0 then List("")
    else
      def wrapLine(remaining: String, acc: List[String]): List[String] =
        if remaining.length <= panelWidth then acc :+ remaining
        else
          val chunk = remaining.substring(0, panelWidth)
          val rest  = remaining.substring(panelWidth)
          wrapLine(rest, acc :+ chunk)

      wrapLine(text, List.empty)

  final case class VisualLinePosition(visualLine: Int, visualColumn: Int)

  private def calculateVisualLinePosition(bufferColumn: Int, panelWidth: Int): VisualLinePosition =
    if panelWidth <= 0 then VisualLinePosition(0, 0)
    else
      val visualLine   = bufferColumn / panelWidth
      val visualColumn = bufferColumn % panelWidth
      VisualLinePosition(visualLine, visualColumn)
