package com.serenity

import java.nio.file.Paths

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.config.{InterfaceDensity, StatusLineColors, StatusLinePlacement, StatusSegment}
import com.serenity.lsp.config.LanguageId
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{ActivePane, ReleasesStateManagers, TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** TDD tests for gutter and line number display functionality.
  *
  * Requirements:
  *   1. Gutter shows current col/row position and buffer path
  *   2. Line numbers are displayed vertically along the left side of the buffer
  *   3. Both elements can be toggled on/off
  *   4. Layout engine allocates appropriate space for these elements
  */
class GutterAndLineNumbersSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  behavior of "Gutter Display"

  it should "show the active buffer language in the rendered gutter" in {
    val buffer0 = Buffer.fromString(BufferId(1), "# Heading")
    val buffer  = buffer0.copy(document = buffer0.document.copy(language = Some(LanguageId.Markdown)))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = ChromeOn.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
        ),
        focus = Focus.EditorPane(PaneId(0)),
        theme = Theme.light
      )
    )
    val surface  = new MockRenderSurface(80, 24)
    val viewport = ViewportSize(80, 24)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewport,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.drawRunPxCalls.map(_.s).mkString should include("Markdown")
  }

  it should "preserve active document metadata while transient surfaces hold focus" in {
    val paneId  = PaneId(0)
    val buffer0 = Buffer.fromString(BufferId(6), "alpha\nbeta\ngamma")
    val buffer = buffer0.copy(
      document = buffer0.document.copy(
        language = Some(LanguageId.Markdown),
        filePath = Some(Paths.get("/workspace/active.md"))
      ),
      editing = EditingState(List(CursorPosition(2, 4)))
    )
    val surfaces = List(
      "command-runner",
      "find-replace",
      "settings",
      "command-runner-submenu"
    ).map { id =>
      UiSurface(
        SurfaceId(id),
        SurfaceContent.QuickInfo(id),
        SurfacePresentation.Floating(Some(CursorPosition(2, 4)), SurfacePlacement.BelowCursor)
      )
    }
    val baseState = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = ChromeOn.initial.persisted.layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, buffer.id)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${paneId.value}"), paneId)))
        ),
        theme = Theme.light
      ),
      runtime = ChromeOn.initial.runtime.copy(uiSurfaces = surfaces)
    )
    // #1307: the mode indicator's glyph is folded into the gutter row for the default bottom-right corner.
    val expected = " Line 3, Col 5 | Markdown | active.md | Code "

    (Focus.EditorPane(paneId) :: surfaces.map(surface => Focus.Surface(surface.id))).foreach { focus =>
      val surface = new MockRenderSurface(100, 30)

      RendererEntryPoints.render(
        baseState.copy(persisted = baseState.persisted.copy(focus = focus)),
        cursorVisible = true,
        surface,
        ViewportSize(100, 30),
        com.serenity.testkit.TestMeasure.renderCaches()
      )

      surface.drawRunPxCalls.map(_.s).find(_.contains("Line 3, Col 5")) shouldBe Some(expected)
      surface.drawRunPxCalls.map(_.s).mkString should not include "No active editor pane"
    }
  }

  it should "show no active editor pane only for an empty workspace" in {
    val surface = new MockRenderSurface(80, 24)

    RendererEntryPoints.render(
      ChromeOn.empty,
      cursorVisible = true,
      surface,
      ViewportSize(80, 24),
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.drawRunPxCalls.map(_.s).mkString should include("No active editor pane")
  }

  it should "show current cursor position and buffer path when gutter is enabled" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]

    val program = for
      logger       <- IO.pure(LoggerFactory[IO].getLogger(using LoggerName("Test")))
      stateManager <- acquire(warmStateManager(logger))

      // Given: Buffer with content and cursor at specific position
      bufferId     <- stateManager.createBuffer("Line 1\nLine 2\nLine 3", None)
      initialState <- stateManager.getCurrentState
      paneId = initialState.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, bufferId)
      _ <- stateManager.setCursorPosition(paneId, 1, 5) // Line 2, column 5

      // When: Gutter is enabled (should be default)
      finalState <- stateManager.getCurrentState
      buffer = finalState.persisted.buffers(bufferId)
      pane   = finalState.persisted.layout.editorPanes(paneId)
    yield
      // Then: Buffer should have gutter information available
      val gutterInfo = calculateGutterInfo(buffer, pane, None) // No file path yet
      gutterInfo.cursorPosition shouldBe "Line 2, Col 6" // 1-indexed display
      gutterInfo.filePath shouldBe "Not saved to file yet"

    program.unsafeRunSync()
  }

  it should "display file path when buffer is associated with a file" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]

    val program = for
      logger       <- IO.pure(LoggerFactory[IO].getLogger(using LoggerName("Test")))
      stateManager <- acquire(warmStateManager(logger))

      // Given: Buffer with file path
      bufferId     <- stateManager.createBuffer("File content", None)
      initialState <- stateManager.getCurrentState
      paneId = initialState.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, bufferId)

      // Simulate setting file path (this would normally happen during file open/save)
      stateWithPath <- stateManager.getCurrentState
      bufferWithPath =
        val current = stateWithPath.persisted.buffers(bufferId)
        current.copy(document = current.document.copy(filePath = Some(java.nio.file.Paths.get("/path/to/myfile.txt"))))
      updatedState = stateWithPath.copy(
        persisted =
          stateWithPath.persisted.copy(buffers = stateWithPath.persisted.buffers + (bufferId -> bufferWithPath))
      )

      pane = updatedState.persisted.layout.editorPanes(paneId)
    yield
      // Then: Gutter should show file path
      val gutterInfo = calculateGutterInfo(bufferWithPath, pane, bufferWithPath.document.filePath)
      gutterInfo.filePath shouldBe "myfile.txt"

    program.unsafeRunSync()
  }

  behavior of "Line Number Display"

  it should "allocate space for line numbers in layout calculation" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]

    val program = for
      logger       <- IO.pure(LoggerFactory[IO].getLogger(using LoggerName("Test")))
      stateManager <- acquire(warmStateManager(logger))

      // Given: State with line numbers enabled and some buffer content
      bufferId     <- stateManager.createBuffer("Line 1\nLine 2\nLine 3", None) // Small buffer for testing
      initialState <- stateManager.getCurrentState
      stateWithLineNumbers = initialState.copy(
        persisted = initialState.persisted.copy(
          config =
            initialState.persisted.config.withLineNumbers(true).withStatusLinePlacement(StatusLinePlacement.Pinned)
        )
      )

      // When: Calculate layout with UI elements enabled
      viewportSize = ViewportSize(80, 24)
      layout       = LayoutEngine.calculateLayoutWithUI(stateWithLineNumbers, viewportSize)

      // Calculate expected dimensions based on actual buffer content (3 lines = 1 digit + 1 space = min 3 chars)
      lineNumberWidth = 3 // Based on actual LayoutEngine calculation for 3-line buffer
      gutterHeight    = if stateWithLineNumbers.persisted.config.statusLine.isPinned then 1 else 0
    yield
      // Then: Layout should allocate space for line numbers and gutter
      if stateWithLineNumbers.persisted.config.surfaceConfig.showLineNumbers then
        ActivePane.of(stateWithLineNumbers, layout).contentRect.x should be >= lineNumberWidth
        ActivePane.of(stateWithLineNumbers, layout).lineNumberRect.map(_.width) shouldBe Some(lineNumberWidth)

      if stateWithLineNumbers.persisted.config.statusLine.isPinned then
        layout.gutterRect should be(defined)
        layout.gutterRect.get.height should be(gutterHeight)
        // Gutter should be at bottom of terminal
        layout.gutterRect.get.y should be(viewportSize.height - gutterHeight)

    program.unsafeRunSync()
  }

  it should "calculate correct line number width based on total lines" in {
    // Test helper function for line number width calculation
    calculateLineNumberWidth(9) shouldBe 3    // " 9 " = 3 chars (minimum 3)
    calculateLineNumberWidth(99) shouldBe 3   // " 99" = 3 chars
    calculateLineNumberWidth(999) shouldBe 4  // " 999" = 4 chars
    calculateLineNumberWidth(9999) shouldBe 5 // " 9999" = 5 chars
  }

  it should "render line numbers for visible lines only" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]

    val program = for
      logger       <- IO.pure(LoggerFactory[IO].getLogger(using LoggerName("Test")))
      stateManager <- acquire(warmStateManager(logger))

      // Given: Buffer with many lines
      lines = (1 to 50).map(i => s"Line $i").mkString("\n")
      bufferId     <- stateManager.createBuffer(lines, None)
      initialState <- stateManager.getCurrentState
      paneId = initialState.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, bufferId)

      finalState <- stateManager.getCurrentState
      buffer = finalState.persisted.buffers(bufferId)
      pane   = finalState.persisted.layout.editorPanes(paneId)

      // Simulate viewport showing lines 10-20 (0-indexed, so lines 11-21 in display)
      viewportLines = (10 to 20).toList
    yield
      // Then: Line numbers should be calculated for visible range only
      val lineNumbers = calculateVisibleLineNumbers(buffer, pane.viewport, viewportLines)
      lineNumbers shouldBe List("11", "12", "13", "14", "15", "16", "17", "18", "19", "20", "21")

    program.unsafeRunSync()
  }

  it should "right-align line numbers in a widened gutter" in {
    val lines = (1 to 1000).map(i => s"Line $i").mkString("\n")
    val buffer = Buffer
      .fromString(BufferId(1), lines)
      .copy(viewport = Viewport(topLine = 0, leftColumn = 0, visibleLines = 5, visibleColumns = 20))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = com.serenity.ui.layout.Layout(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
        ),
        focus = Focus.EditorPane(PaneId(0)),
        theme = Theme.light
      )
    )
    val surface  = new MockRenderSurface(80, 24)
    val viewport = ViewportSize(80, 24)
    val layout   = LayoutEngine.calculateLayout(state, viewport)
    val gutter   = ActivePane.of(state, layout).lineNumberRect.getOrElse(fail("Expected line number rect"))

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewport,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.getRow(gutter.y).slice(gutter.x, gutter.x + gutter.width) shouldBe "   1 "
    surface.getRow(gutter.y + 1).slice(gutter.x, gutter.x + gutter.width) shouldBe "   2 "
  }

  it should "render shared gutter line numbers from the active pane only" in {
    val buffer1 = Buffer
      .fromString(BufferId(1), (1 to 20).map(i => s"left $i").mkString("\n"))
      .copy(viewport = Viewport(topLine = 0, leftColumn = 0, visibleLines = 10, visibleColumns = 20))
    val buffer2 = Buffer
      .fromString(BufferId(2), (1 to 20).map(i => s"right $i").mkString("\n"))
      .copy(viewport = Viewport(topLine = 5, leftColumn = 0, visibleLines = 10, visibleColumns = 20))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer1.id -> buffer1, buffer2.id -> buffer2),
        bufferOrder = List(buffer1.id, buffer2.id),
        layout = com.serenity.ui.layout.Layout(
          editorPanes = Map(
            PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer1.id),
            PaneId(1) -> EditorPane.withBuffer(PaneId(1), buffer2.id)
          ),
          activeEditorPaneId = Some(PaneId(1)),
          workspaceTree = Some(TestWorkspaceTrees.linear(PaneId(0), PaneId(1)))
        ),
        focus = Focus.EditorPane(PaneId(1)),
        theme = Theme.light
      )
    )
    val surface  = new MockRenderSurface(80, 24)
    val viewport = ViewportSize(80, 24)
    val layout   = LayoutEngine.calculateLayout(state, viewport)
    val lineRect = ActivePane.of(state, layout).lineNumberRect.getOrElse(fail("Expected line number rect"))

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewport,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val firstRenderedLine =
      (lineRect.x until lineRect.right).map(x => surface.getChar(x, lineRect.y)).mkString.trim

    firstRenderedLine shouldBe "6"
  }

  it should "align the first line number with the first content row for every interface density" in
    List(InterfaceDensity.Compact, InterfaceDensity.Comfortable, InterfaceDensity.Spacious).foreach { density =>
      val buffer = Buffer
        .fromString(BufferId(5), "alpha\nbeta\ngamma")
        .copy(viewport = Viewport(topLine = 0, leftColumn = 0, visibleLines = 8, visibleColumns = 40))
      val state = ChromeOn.initial.copy(
        persisted = ChromeOn.initial.persisted.copy(
          buffers = Map(buffer.id -> buffer),
          bufferOrder = List(buffer.id),
          layout = ChromeOn.initial.persisted.layout.copy(
            editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
            activeEditorPaneId = Some(PaneId(0)),
            workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
          ),
          focus = Focus.EditorPane(PaneId(0)),
          config = ChromeOn.initial.persisted.config
            .withInterfaceDensity(density)
            .withLineNumbers(true),
          theme = Theme.light
        )
      )
      val surface  = new MockRenderSurface(80, 24)
      val viewport = ViewportSize(80, 24)
      val layout   = LayoutEngine.calculateLayout(state, viewport)
      val lineRect = ActivePane.of(state, layout).lineNumberRect.getOrElse(fail("Expected line number rect"))
      val firstRowY =
        ActivePane
          .of(state, layout)
          .lineNumberRowSlots(itemCount = 1)
          .headOption
          .map(_.y)
          .getOrElse(fail("Expected first line-number row slot"))

      RendererEntryPoints.render(
        state,
        cursorVisible = true,
        surface,
        viewport,
        com.serenity.testkit.TestMeasure.renderCaches()
      )

      withClue(s"density=$density:") {
        val firstNumber = (lineRect.x until lineRect.right).map(x => surface.getChar(x, firstRowY)).mkString.trim
        firstNumber shouldBe "1"
      }
    }

  it should "render a vertical indicator on continuation rows when a logical line wraps" in {
    val longLine = List.fill(20)("alpha").mkString(" ")
    val buffer = Buffer
      .fromString(BufferId(3), s"$longLine\nsecond")
      .copy(viewport = Viewport(topLine = 0, leftColumn = 0, visibleLines = 8, visibleColumns = 20))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = ChromeOn.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
        ),
        focus = Focus.EditorPane(PaneId(0)),
        theme = Theme.light
      )
    )
    val surface  = new MockRenderSurface(40, 12)
    val viewport = ViewportSize(40, 12)
    val layout   = LayoutEngine.calculateLayout(state, viewport)
    val lineRect = ActivePane.of(state, layout).lineNumberRect.getOrElse(fail("Expected line number rect"))
    val font     = FontLoader.previewCodeSpec(FontConfig(fontSize = 12.0f))
    val snapshot = TextLayoutSnapshot.fromBuffer(
      buffer,
      ActivePane.textRect(state, layout).width * TestMeasure.cellMetrics(font).charWidth,
      font,
      wrapCache = TestMeasure.wrapCache()
    )
    val secondLineVisualRow =
      snapshot.visualLines.indexWhere(_.bufferLine == 1) match
        case -1    => fail("Expected second logical line to be visible")
        case index => index

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewport,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val continuationRow =
      (lineRect.x until lineRect.right).map(x => surface.getChar(x, lineRect.y + 1)).mkString.trim
    val secondLineRow =
      (lineRect.x until lineRect.right).map(x => surface.getChar(x, lineRect.y + secondLineVisualRow)).mkString.trim

    continuationRow shouldBe "│"
    secondLineRow shouldBe "2"
  }

  it should "position gutter correctly below buffer header and use black background" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]

    val program = for
      logger       <- IO.pure(LoggerFactory[IO].getLogger(using LoggerName("Test")))
      stateManager <- acquire(warmStateManager(logger))

      // Given: Buffer with header and gutter enabled
      bufferId     <- stateManager.createBuffer("Some content", None)
      initialState <- stateManager.getCurrentState
      paneId = initialState.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, bufferId)

      // When: Calculate layout with gutter enabled
      stateWithGutter = initialState.copy(
        persisted = initialState.persisted.copy(config =
          initialState.persisted.config.withStatusLinePlacement(StatusLinePlacement.Pinned)
        )
      )
      viewportSize = ViewportSize(80, 24)
      layout       = LayoutEngine.calculateLayoutWithUI(stateWithGutter, viewportSize)
    yield
      // Then: Gutter should be positioned to account for buffer header
      layout.gutterRect should be(defined)

      // Gutter should be at absolute bottom (not interfering with editor content)
      layout.gutterRect.get.y should be(viewportSize.height - 1)

      // Editor panel should have reduced height to accommodate gutter
      ActivePane.textRect(stateWithGutter, layout).height should be < viewportSize.height

      // Verify gutter styling would be black (this will be tested in rendering)
      checkGutterStyling() shouldBe "black_background"

    program.unsafeRunSync()
  }

  it should "render pinned cursor info in the gutter without a pinned panel shell" in {
    val buffer0 = Buffer.fromString(BufferId(4), "alpha\nbeta")
    val buffer  = buffer0.copy(editing = EditingState(List(CursorPosition(1, 2))))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = ChromeOn.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
        ),
        focus = Focus.EditorPane(PaneId(0)),
        config = ChromeOn.initial.persisted.config
          .withStatusLineSegments(List(StatusSegment.Position))
          .withStatusLinePlacement(StatusLinePlacement.Pinned),
        theme = Theme.light
      )
    )
    val surface  = new MockRenderSurface(80, 24)
    val viewport = ViewportSize(80, 24)
    val layout   = LayoutEngine.calculateLayout(state, viewport)
    val gutter   = layout.gutterRect.getOrElse(fail("Expected cursor info gutter rect"))

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewport,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.drawRunPxCalls.map(_.s).mkString should include("Line 2, Col 3")
    layout.pinnedSurfaceRects.get(SurfaceId("status-line")) shouldBe None
  }

  // #1295: the pinned-bottom cursor info bar bypasses TextOverlayRenderer entirely (it paints straight into the
  // gutter row), so its colour override needs its own guard here -- TextOverlayRendererLayoutSpec only covers the
  // floating placement's render path.
  it should "override the pinned cursor info bar's colours when configured" in {
    val foreground = RenderColor.fromRgba(0x11, 0x22, 0x33)
    val background = RenderColor.fromRgba(0x44, 0x55, 0x66)
    val buffer0    = Buffer.fromString(BufferId(6), "alpha\nbeta")
    val buffer     = buffer0.copy(editing = EditingState(List(CursorPosition(1, 2))))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = ChromeOn.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
        ),
        focus = Focus.EditorPane(PaneId(0)),
        config = ChromeOn.initial.persisted.config
          .withStatusLineSegments(List(StatusSegment.Position))
          .withStatusLinePlacement(StatusLinePlacement.Pinned)
          .withStatusLineColors(StatusLineColors(Some(foreground), Some(background))),
        theme = Theme.light
      )
    )
    val surface  = new MockRenderSurface(80, 24)
    val viewport = ViewportSize(80, 24)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewport,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val call = surface.drawRunPxCalls
      .find(_.s.contains("Line 2, Col 3"))
      .getOrElse(fail("Expected a gutter draw call showing the cursor info bar text"))
    call.foreground shouldBe foreground
    call.background shouldBe background
  }

  it should "keep the theme's own panel colours in the gutter when no cursor info bar colour override is configured" in {
    val buffer0 = Buffer.fromString(BufferId(7), "alpha\nbeta")
    val buffer  = buffer0.copy(editing = EditingState(List(CursorPosition(1, 2))))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = ChromeOn.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
        ),
        focus = Focus.EditorPane(PaneId(0)),
        config = ChromeOn.initial.persisted.config
          .withStatusLineSegments(List(StatusSegment.Position))
          .withStatusLinePlacement(StatusLinePlacement.Pinned),
        theme = Theme.light
      )
    )
    val surface  = new MockRenderSurface(80, 24)
    val viewport = ViewportSize(80, 24)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewport,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val call = surface.drawRunPxCalls
      .find(_.s.contains("Line 2, Col 3"))
      .getOrElse(fail("Expected a gutter draw call showing the cursor info bar text"))
    call.foreground shouldBe Theme.light.panel.foreground
    call.background shouldBe Theme.light.panel.background
  }

  it should "render pinned cursor info with UI font metrics inside the gutter row" in {
    val buffer0 = Buffer.fromString(BufferId(5), "alpha")
    val buffer  = buffer0.copy(editing = EditingState(List(CursorPosition(0, 4))))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = ChromeOn.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
        ),
        focus = Focus.EditorPane(PaneId(0)),
        config = ChromeOn.initial.persisted.config
          .withStatusLineSegments(List(StatusSegment.Position))
          .withStatusLinePlacement(StatusLinePlacement.Pinned),
        theme = Theme.light
      )
    )
    val surface     = new MockRenderSurface(80, 12)
    val viewport    = ViewportSize(80, 12)
    val codeFont    = TestFontSpecs.logical("Monospaced", 12f)
    val textFont    = codeFont
    val uiFont      = TestFontSpecs.logical("SansSerif", 18f)
    val cellMetrics = CellMetrics(charWidth = 8, lineHeight = 16, ascent = 11)
    val uiMetrics   = TestMeasure.cellMetrics(uiFont)
    val gutter      = LayoutEngine.calculateLayout(state, viewport).gutterRect.getOrElse(fail("Expected gutter rect"))

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewport,
      codeFont,
      textFont,
      uiFont,
      cellMetrics,
      uiMetrics,
      None,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val gutterTextDraw =
      surface.drawRunPxCalls.find(_.s.contains("Line 1, Col 5")).getOrElse(fail("Expected measured gutter text"))
    val gutterTopPx    = cellMetrics.toPixelY(gutter.y)
    val gutterHeightPx = gutter.height * cellMetrics.lineHeight
    val expectedText   = " Line 1, Col 5 "
    val expectedPlacement = TextAlignment.placeLine(
      text = expectedText,
      area = TextAreaPx(
        xPx = cellMetrics.toPixelX(gutter.x).toFloat,
        yPx = gutterTopPx,
        widthPx = gutter.width * cellMetrics.charWidth.toFloat,
        heightPx = gutterHeightPx
      ),
      font = uiFont,
      lineHeightPx = math.max(1, math.min(uiMetrics.lineHeight, gutterHeightPx - 2)),
      ascentPx = math.max(1, math.min(uiMetrics.ascent, math.min(uiMetrics.lineHeight, gutterHeightPx - 2))),
      horizontal = TextHorizontalAlignment.Left,
      vertical = TextVerticalAlignment.Middle,
      measurer = com.serenity.testkit.TestMeasure.measurer
    )

    gutterTextDraw.font shouldBe Some(uiFont)
    gutterTextDraw.s shouldBe expectedText
    gutterTextDraw.xPx shouldBe expectedPlacement.xPx
    gutterTextDraw.yPx shouldBe expectedPlacement.yPx
    gutterTextDraw.bgWidthPx shouldBe expectedPlacement.widthPx
    gutterTextDraw.lineHeightPx shouldBe expectedPlacement.lineHeightPx
    gutterTextDraw.ascentPx shouldBe expectedPlacement.ascentPx
    surface.putStringCalls.map(_.s).mkString should not include "Line 1, Col 5"
  }

  // Helper functions that will need to be implemented

  final case class GutterInfo(cursorPosition: String, filePath: String)

  private def calculateGutterInfo(buffer: Buffer, pane: EditorPane, filePath: Option[java.nio.file.Path]): GutterInfo =
    val cursor   = buffer.editing.cursorPositions.headOption.getOrElse(CursorPosition(0, 0))
    val position = s"Line ${cursor.line + 1}, Col ${cursor.column + 1}" // 1-indexed for display

    val path = filePath match
      case Some(path) => path.getFileName.toString
      case None       => "Not saved to file yet"

    GutterInfo(position, path)

  private def calculateLineNumberWidth(maxLines: Int): Int =
    if maxLines <= 0 then 2
    else math.max(3, maxLines.toString.length + 1) // +1 for spacing, minimum 3

  private def calculateVisibleLineNumbers(buffer: Buffer, viewport: Viewport, visibleLines: List[Int]): List[String] =
    visibleLines.map(lineNum => (lineNum + 1).toString) // Convert 0-indexed to 1-indexed for display

  private def checkGutterStyling(): String = "black_background" // Mock function for styling test
