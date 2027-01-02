package com.serenity

import com.serenity.command.*
import com.serenity.config.AppConfigOps.*
import com.serenity.config.InterfaceDensity
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.ActivePane
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CursorOverlayLayoutSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  /** The gap Comfortable density leaves between the caret's row and a surface below it. */
  private val ComfortableOverlayGapRows = 1

  /** The cell row the caret is painted in: a prose row can be taller than a cell, so its line number is not its row. */
  private def caretRowOf(state: AppState, layout: CalculatedLayout, cursor: CursorPosition): Int =
    MeasuredRows.caretRow(state, layout, paneId, cursor).getOrElse(fail(s"Expected $cursor to be painted"))

  private def baseState(cursor: CursorPosition = CursorPosition(6, 18)): AppState =
    val buffer = Buffer
      .fromString(
        bufferId,
        List.fill(20)("abcdefghijklmnopqrstuvwxyz").mkString("\n")
      )
      .copy(editing = EditingState(List(cursor)))
    val pane = EditorPane.withBuffer(paneId, bufferId)

    val initial = AppState.initial(ChromeOn.config)
    initial.copy(
      persisted = initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = initial.runtime.copy(anchorWraps = com.serenity.testkit.TestMeasure.anchorWraps())
    )

  "LayoutEngine.calculateLayout" should "place a peek overlay above the anchored cursor when space is available" in {
    val base = baseState()
    val state = base.copy(
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("peek"),
            SurfaceContent.QuickInfo("map(value: A => B): List[B]"),
            SurfacePresentation.Floating(Some(CursorPosition(6, 18)), SurfacePlacement.AboveCursor),
            dismissOnMove = true
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    layout.aboveCursorOverlayRect shouldBe defined
    layout.belowCursorOverlayRect shouldBe None

    val rect          = layout.aboveCursorOverlayRect.get
    val paneRect      = ActivePane.textColumn(state, layout, paneId)
    val contentRect   = CursorLayout.contentRectForPane(paneRect)
    val contentTopY   = paneRect.y + 1
    val cursorScreenY = contentTopY + 6

    rect.bottom should be <= cursorScreenY
    rect.x shouldBe contentRect.x
    rect.width shouldBe contentRect.width
    rect.right shouldBe contentRect.right
    rect.y should be >= contentTopY
  }

  it should "clamp an above-cursor peek overlay into the active pane when the cursor is near the top" in {
    val base = baseState(cursor = CursorPosition(0, 5))
    val state = base.copy(
      persisted = base.persisted
        .copy(config = AppState.initial(ChromeOn.config).persisted.config.withUiElementGap(Some(0.5))),
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("peek-top"),
            SurfaceContent.QuickInfo("near-top"),
            SurfacePresentation.Floating(Some(CursorPosition(0, 5)), SurfacePlacement.AboveCursor),
            dismissOnMove = true
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 20))

    layout.aboveCursorOverlayRect shouldBe defined

    val rect        = layout.aboveCursorOverlayRect.get
    val paneRect    = ActivePane.textColumn(state, layout, paneId)
    val contentRect = CursorLayout.contentRectForPane(paneRect)
    val contentTopY = paneRect.y + 1

    rect.y shouldBe contentTopY
    rect.bottom should be <= paneRect.bottom
    rect.x shouldBe contentRect.x
    rect.width shouldBe contentRect.width
    layout.floatingOverlayOffsetRows(SurfaceId("peek-top")) shouldBe 0.0
  }

  it should "place an active command runner below the editor cursor when there is room" in {
    val base = baseState()
    val state = base.copy(
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(
              CommandRunner(
                isActive = true,
                surface = CommandRunnerSurface.Palette(
                  CommandPaletteState(searchTerm = "", selectedIndex = 0, filteredCommands = List.empty)
                )
              )
            ),
            SurfacePresentation.Floating(Some(CursorPosition(6, 18)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    layout.aboveCursorOverlayRect shouldBe None
    layout.belowCursorOverlayRect shouldBe defined

    val rect        = layout.belowCursorOverlayRect.get
    val paneRect    = ActivePane.textColumn(state, layout, paneId)
    val contentRect = CursorLayout.contentRectForPane(paneRect)

    rect.y shouldBe caretRowOf(state, layout, CursorPosition(6, 18)) + 1 + ComfortableOverlayGapRows
    // Horizontally centered on screen, not cursor-anchored (bug fix): the palette's width and content bear no
    // relationship to the cursor's column, so its x position is derived from `contentRect`, independent of the
    // cursor's column (18) used to place this surface.
    rect.x shouldBe contentRect.x + (contentRect.width - 72) / 2
    rect.width shouldBe 72
    rect.right should be < contentRect.right
    rect.bottom should be <= paneRect.bottom
  }

  it should "place compact command runner overlays directly below the cursor's text line" in {
    val base = baseState()
    val state = base.copy(
      persisted = base.persisted.copy(config =
        AppState
          .initial(ChromeOn.config)
          .persisted
          .config
          .withInterfaceDensity(com.serenity.config.InterfaceDensity.Compact)
      ),
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(
              CommandRunner(
                isActive = true,
                surface = CommandRunnerSurface.Palette(
                  CommandPaletteState(searchTerm = "", selectedIndex = 0, filteredCommands = List.empty)
                )
              )
            ),
            SurfacePresentation.Floating(Some(CursorPosition(6, 18)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    val rect = layout.belowCursorOverlayRect.getOrElse(fail("Expected command runner overlay"))

    val lineBottomRow = LayoutEngine
      .laidOutPanes(state, layout)
      .anchorBottomRow(paneId, CursorPosition(6, 18))
      .getOrElse(fail("Expected the caret's line to be painted"))
    rect.y shouldBe math.max(caretRowOf(state, layout, CursorPosition(6, 18)) + 1, lineBottomRow)
  }

  it should "use the explicit command runner cursor gap instead of the interface gap" in {
    val base = baseState()
    val state = base.copy(
      persisted = base.persisted
        .copy(config =
          AppState
            .initial(ChromeOn.config)
            .persisted
            .config
            .withUiElementGap(Some(0))
            .withCommandRunnerCursorGapRows(Some(3))
        ),
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(
              CommandRunner(isActive = true, surface = CommandRunnerSurface.Palette(CommandPaletteState()))
            ),
            SurfacePresentation.Floating(Some(CursorPosition(6, 18)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))
    val rect   = layout.belowCursorOverlayRect.getOrElse(fail("Expected command runner overlay"))

    rect.y shouldBe caretRowOf(state, layout, CursorPosition(6, 18)) + 1 + 3
  }

  it should "place command runner overlays immediately below a top-row cursor" in {
    val cursor = CursorPosition(0, 0)
    val base   = baseState(cursor = cursor)
    val state = base.copy(
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(
              CommandRunner(
                isActive = true,
                surface = CommandRunnerSurface.Palette(
                  CommandPaletteState(searchTerm = "", selectedIndex = 0, filteredCommands = List.empty)
                )
              )
            ),
            SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    val rect        = layout.belowCursorOverlayRect.getOrElse(fail("Expected command runner overlay"))
    val paneRect    = ActivePane.textColumn(state, layout, paneId)
    val contentRect = CursorLayout.contentRectForPane(paneRect)

    rect.y shouldBe contentRect.y + 2
  }

  it should "place command runner overlays from the live editor cursor rather than a stale surface anchor" in {
    val cursor      = CursorPosition(0, 0)
    val staleAnchor = CursorPosition(3, 0)
    val base        = baseState(cursor = cursor)
    val state = base.copy(
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(
              CommandRunner(
                isActive = true,
                surface = CommandRunnerSurface.Palette(
                  CommandPaletteState(searchTerm = "", selectedIndex = 0, filteredCommands = List.empty)
                )
              )
            ),
            SurfacePresentation.Floating(Some(staleAnchor), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    val rect        = layout.belowCursorOverlayRect.getOrElse(fail("Expected command runner overlay"))
    val paneRect    = ActivePane.textColumn(state, layout, paneId)
    val contentRect = CursorLayout.contentRectForPane(paneRect)

    rect.y shouldBe contentRect.y + 2
  }

  it should "place command runner overlays below the visible wrapped cursor row" in {
    val longLine = "a" * 260
    val cursor   = CursorPosition(0, 215)
    val buffer = Buffer
      .fromString(bufferId, longLine)
      .copy(
        editing = EditingState(List(cursor)),
        viewport = Viewport(topLine = 0, topVisualLine = 2, leftColumn = 0, visibleColumns = 80, visibleLines = 20)
      )
    val pane    = EditorPane.withBuffer(paneId, bufferId)
    val initial = AppState.initial(ChromeOn.config)
    val state = initial.copy(
      persisted = initial.persisted.copy(
        config = initial.persisted.config.withUiElementGap(Some(1)),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("command-runner"))
      ),
      runtime = initial.runtime.copy(
        // Rows are counted in cells: the viewport's `topVisualLine` below is the wrapped row of a cell grid, whose gap
        // is set to the cell the windowed editor leaves by default.
        capabilities = com.serenity.frontend.FrontendCapabilities.tui(),
        uiSurfaces = List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(
              CommandRunner(
                isActive = true,
                surface = CommandRunnerSurface.Palette(
                  CommandPaletteState(searchTerm = "", selectedIndex = 0, filteredCommands = List.empty)
                )
              )
            ),
            SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    val rect        = layout.belowCursorOverlayRect.getOrElse(fail("Expected command runner overlay"))
    val paneRect    = ActivePane.textColumn(state, layout, paneId)
    val contentRect = CursorLayout.contentRectForPane(paneRect)

    rect.y shouldBe contentRect.y + 2
  }

  it should "place command runner overlays below the visible unwrapped cursor row after scrolling past long lines" in {
    val longLine = "a" * 260
    val cursor   = CursorPosition(31, 0)
    val lines =
      (0 until 60).map {
        case 16 => longLine
        case i  => s"line $i"
      }
    val buffer = Buffer
      .fromString(bufferId, lines.mkString("\n"))
      .copy(
        editing = EditingState(List(cursor)),
        viewport = Viewport(topLine = 8, leftColumn = 0, visibleLines = 30, visibleColumns = 80)
      )
    val pane    = EditorPane.withBuffer(paneId, bufferId)
    val initial = AppState.initial(ChromeOn.config)
    val state = initial.copy(
      persisted = initial.persisted.copy(
        config = initial.persisted.config.withWordWrap(false).withFontConfig(MeasuredRows.driftingFontConfig),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("command-runner"))
      ),
      runtime = initial.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(
              CommandRunner(
                isActive = true,
                surface = CommandRunnerSurface.Palette(
                  CommandPaletteState(searchTerm = "", selectedIndex = 0, filteredCommands = List.empty)
                )
              )
            ),
            SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 40))

    val rect = layout.belowCursorOverlayRect.getOrElse(fail("Expected command runner overlay"))
    val caretRow =
      MeasuredRows.caretRow(state, layout, paneId, cursor).getOrElse(fail("Expected the cursor to be painted"))

    rect.y shouldBe caretRow + 2
  }

  it should "size command runner overlays from configured visible rows" in {
    val base = baseState()
    val state = base.copy(
      persisted = base.persisted
        .copy(config = AppState.initial(ChromeOn.config).persisted.config.withCommandRunnerVisibleRows(Some(7))),
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(
              CommandRunner(
                isActive = true,
                surface = CommandRunnerSurface.Palette(
                  CommandPaletteState(searchTerm = "", selectedIndex = 0, filteredCommands = List.empty)
                )
              )
            ),
            SurfacePresentation.Floating(Some(CursorPosition(6, 18)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    layout.belowCursorOverlayRect.map(_.height) shouldBe Some(18)
  }

  it should "apply configured gaps below the cursor and between stacked overlays" in {
    val commands = List(Command.typed("open", "Open file", CommandIntent.File(FileIntent.OpenFile)))
    val registry = CommandRegistry(commands)
    val runner = CommandRunner.empty
      .activate(registry, ChromeOn.config)
      .updateSearchTerm("op")(using registry)
    val cursor = CursorPosition(1, 2)
    val base   = baseState(cursor = cursor)
    val state = base.copy(
      persisted = base.persisted
        .copy(config = AppState.initial(ChromeOn.config).persisted.config.withUiElementGap(Some(2))),
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("contextual-toolbar"),
            SurfaceContent.ContextualToolbar(ContextualToolbarState()),
            SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
          ),
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 40))
    val stack  = layout.belowCursorOverlayStack.toMap

    val toolbarRect = stack.getOrElse(SurfaceId("contextual-toolbar"), fail("Expected toolbar overlay"))
    val runnerRect  = stack.getOrElse(SurfaceId("command-runner"), fail("Expected command runner overlay"))

    toolbarRect.y shouldBe caretRowOf(state, layout, cursor) + 1 + 2
    runnerRect.y shouldBe toolbarRect.bottom + 2
  }

  it should "preserve fractional cursor and nested-surface gaps as logical-pixel offsets" in {
    val cursor = CursorPosition(1, 2)
    val runner = CommandRunner.empty.activate(CommandRegistry.default, ChromeOn.config)
    val base   = baseState(cursor = cursor)
    val state = base.copy(
      persisted = base.persisted.copy(config =
        AppState
          .initial(ChromeOn.config)
          .persisted
          .config
          .withAppMode(com.serenity.config.AppMode.Prose)
          .withUiElementGap(Some(0.25))
          .withCommandRunnerCursorGapRows(Some(0.5))
      ),
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("contextual-toolbar"),
            SurfaceContent.ContextualToolbar(ContextualToolbarState()),
            SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
          ),
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    // Below the cursor now that prose rows are shorter than the grid's leave room under it, and tall enough a window
    // that the runner's half row is not clamped away at the bottom: the offsets point down, not up.
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 40))

    layout.floatingOverlayOffsetRows(SurfaceId("contextual-toolbar")) shouldBe 0.25
    layout.floatingOverlayOffsetRows(SurfaceId("command-runner")) shouldBe 0.5
  }

  it should "size a find overlay to fit its header, query row and footer" in {
    val base = baseState()
    val state = base.copy(
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("find"),
            SurfaceContent.ModalWorkflow(
              Modal.Find(TextField.of("needle"), Vector(FindResult(1, 0), FindResult(3, 0)), 0)
            ),
            SurfacePresentation.Floating(Some(CursorPosition(6, 18)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    layout.belowCursorOverlayRect.map(_.height) shouldBe Some(5)
  }

  it should "size a close prompt overlay to fit its text and density-aware action targets" in {
    val base   = baseState()
    val prompt = Modal.Confirm(ConfirmPrompt.closeUnsaved("Buffer 0 - unsaved"))
    val state = base.copy(
      runtime = base.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            SurfaceId("close"),
            SurfaceContent.ModalWorkflow(prompt),
            SurfacePresentation.Floating(Some(CursorPosition(6, 18)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

    layout.belowCursorOverlayRect.map(_.height) shouldBe Some(
      ModalSurfaceComposition.frameHeightFor(prompt, layout.belowCursorOverlayRect.map(_.width).getOrElse(0), state)
    )
  }

  // Five rows -- two fields, the actions, the scope and the status -- of 21 or 27 px and 8 px of padding above and below
  // them are 121 or 151 px, which take 8 or 10 cells of 16 px.
  it should "size a replace overlay to fit fields, actions, scope, and status" in
    List(InterfaceDensity.Comfortable -> 8, InterfaceDensity.Spacious -> 10).foreach { (density, cells) =>
      val modal = Modal.ReplaceWorkflow(ReplaceWorkflowState(statusMessage = Some("3 matches will be replaced")))
      val base  = baseState()
      val state = base.copy(
        persisted = base.persisted.copy(config = base.persisted.config.withInterfaceDensity(density)),
        runtime = base.runtime.copy(uiSurfaces =
          List(
            UiSurface(
              SurfaceId("replace"),
              SurfaceContent.ModalWorkflow(modal),
              SurfacePresentation.Floating(Some(CursorPosition(6, 18)), SurfacePlacement.BelowCursor)
            )
          )
        )
      )

      val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))

      layout.belowCursorOverlayRect.map(_.height) shouldBe Some(cells)
    }
end CursorOverlayLayoutSpec
