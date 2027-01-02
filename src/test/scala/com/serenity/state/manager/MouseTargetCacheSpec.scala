package com.serenity.state.manager

import com.serenity.command.{Command, CommandPaletteState, CommandRegistry, CommandRunner, CommandRunnerSurface}
import com.serenity.config.{AppConfig, InterfaceDensity, StatusLinePlacement, TextAreaInsets, WrapColumn}
import com.serenity.frontend.FrontendCapabilities
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{EditingStateFixtures, TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{Layout, LayoutEngine, ViewportSize, WorkspaceNode, WorkspaceNodeId, WorkspaceTree}
import com.serenity.ui.renderer.RendererEntryPoints
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MouseTargetCacheSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId             = PaneId(0)
  private val bufferId           = BufferId(1)
  private val authoritativeScene = AuthoritativeUiScene(TestMeasure.wrapCache())

  private def stateWith(buffer: Buffer, config: AppConfig = AppConfig.default): AppState =
    AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, buffer.id)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${paneId.value}"), paneId)))
        ),
        focus = Focus.EditorPane(paneId),
        config = config
      )
    )

  "MouseTargetLayoutKey" should "ignore cursor and selection changes during mouse drags" in {
    val plainBuffer = Buffer.fromString(bufferId, "alpha\nbeta\ngamma")
    val buffer      = plainBuffer.copy(editing = EditingState(List(CursorPosition(0, 1))))
    val state       = stateWith(buffer)
    val draggedState = state.copy(persisted =
      state.persisted.copy(
        buffers = state.persisted.buffers.updated(
          bufferId,
          buffer.copy(
            editing = EditingStateFixtures(
              cursors = List(CursorPosition(1, 3)),
              selection = Some(Selection(CursorPosition(0, 1), CursorPosition(1, 3)))
            )
          )
        )
      )
    )

    authoritativeScene.layoutKeyFor(state, ViewportSize(80, 24)) shouldBe
      authoritativeScene.layoutKeyFor(draggedState, ViewportSize(80, 24))
  }

  it should "reuse the same key instance without rewalking panes/buffers/surfaces when nothing layout-relevant changed" in {
    val buffer = Buffer.fromString(bufferId, "alpha\nbeta\ngamma")
    val state  = stateWith(buffer)
    // Touches only a field AuthoritativeUiScene.layoutKeyFor never reads, so layout/buffers/uiSurfaces/config/focus
    // all stay reference-identical to the previous call.
    val unrelatedChange = state.copy(runtime = state.runtime.copy(clipboard = Some("copied text")))

    val first  = authoritativeScene.layoutKeyFor(state, ViewportSize(80, 24))
    val second = authoritativeScene.layoutKeyFor(unrelatedChange, ViewportSize(80, 24))

    second should be theSameInstanceAs first
  }

  it should "bring the floating status line back into the key once a typing burst goes quiet" in {
    val floating = AppConfig.default.withStatusLinePlacement(StatusLinePlacement.Floating)
    val state    = stateWith(Buffer.fromString(bufferId, "alpha"), floating)
    val typing   = state.copy(runtime = state.runtime.observeTyping(1L))
    val quiet    = typing.copy(runtime = typing.runtime.copy(typingActivity = TypingActivity.idle))
    val scene    = AuthoritativeUiScene(TestMeasure.wrapCache())

    quiet.floatingStatusLineSurface should not be empty
    scene.layoutKeyFor(typing, ViewportSize(80, 24)).derivedStatusLineSurface shouldBe empty
    scene.layoutKeyFor(quiet, ViewportSize(80, 24)).derivedStatusLineSurface shouldBe quiet.floatingStatusLineSurface
  }

  it should "hold the cursor gap the palette is placed with, in a terminal too" in {
    val window   = stateWith(Buffer.fromString(bufferId, "alpha"))
    val terminal = window.copy(runtime = window.runtime.copy(capabilities = FrontendCapabilities.tui()))
    for state <- List(window, terminal) do
      authoritativeScene.layoutKeyFor(state, ViewportSize(80, 24)).commandRunnerCursorGapRows shouldBe
        state.effectiveCommandRunnerCursorGapRows
  }

  it should "cache full editor pane layouts for mouse hit testing" in {
    val config = AppConfig.default.withTextAreaInsets(TextAreaInsets.percent(0.15, 0.10))
    val state  = stateWith(Buffer.fromString(bufferId, "alpha\nbeta"), config)
    val size   = ViewportSize(80, 24)
    val cache  = MouseTargetCache.fromState(state, size, authoritativeScene)
    val layout = LayoutEngine.calculateLayoutWithUI(state, size)

    cache.scene.paneLayouts shouldBe LayoutEngine.calculateEditorPaneLayouts(state, layout)
    cache.scene.paneLayouts(paneId).headerRect.bottom.shouldBe(cache.scene.paneLayouts(paneId).contentRect.y)
  }

  it should "cache the authoritative scene used for mouse-target geometry" in {
    val state  = stateWith(Buffer.fromString(bufferId, "alpha\nbeta"))
    val size   = ViewportSize(80, 24)
    val cache  = MouseTargetCache.fromState(state, size, authoritativeScene)
    val reused = MouseTargetCache.fromState(state, size, authoritativeScene)
    val layout = LayoutEngine.calculateLayoutWithUI(state, size)

    cache.scene.editorContract.workspace.paneLayouts shouldBe cache.scene.paneLayouts
    cache.scene.calculatedLayout shouldBe layout
    reused.scene should be theSameInstanceAs cache.scene
  }

  it should "reuse the prepared scene for cursor-only state changes" in {
    val buffer = Buffer.fromString(bufferId, "alpha beta")
    val state  = stateWith(buffer.copy(editing = EditingState(List(CursorPosition(0, 1)))))
    val moved  = stateWith(buffer.copy(editing = EditingState(List(CursorPosition(0, 5)))))
    val size   = ViewportSize(80, 24)
    val scene  = MouseTargetCache.fromState(state, size, authoritativeScene).scene

    MouseTargetCache.fromState(moved, size, authoritativeScene).scene should be theSameInstanceAs scene
  }

  it should "use the renderer's proportional wrapped snapshot for hit testing" in {
    val state = stateWith(Buffer.fromString(bufferId, (1 to 20).map(_ => "proportional").mkString(" ")))
    val size  = ViewportSize(80, 24)
    val mono  = TestFontSpecs.logical("Monospaced", 12f)
    val text =
      com.serenity.ui.fonts.FontLoader
        .previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Prose)
    val surface = new com.serenity.MockRenderSurface(size.width, size.height)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      size,
      mono,
      text,
      TestMeasure.cellMetrics(mono),
      None,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val cache    = MouseTargetCache.fromState(state, size, authoritativeScene)
    val snapshot = cache.scene.textSnapshot(paneId).getOrElse(fail("expected prepared text snapshot"))

    snapshot.usesMeasuredLayout shouldBe true
    snapshot.isProportional shouldBe true
    snapshot.visualLines.size should be > 1
    cache.scene should be theSameInstanceAs MouseTargetCache.fromState(state, size, authoritativeScene).scene
  }

  it should "wrap a prose pane at the pane's width on the render grid" in {
    val state = stateWith(Buffer.fromString(bufferId, "abcdefghij" * 12))
    val size  = ViewportSize(80, 24)
    val cache = MouseTargetCache.fromState(state, size, authoritativeScene)
    val codeFont =
      com.serenity.ui.fonts.FontLoader
        .previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Code)
    val textFont =
      com.serenity.ui.fonts.FontLoader
        .previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Prose)
    val snapshot    = cache.scene.textSnapshot(paneId).getOrElse(fail("expected prepared text snapshot"))
    val contentRect = cache.scene.paneLayouts(paneId).contentRect

    TestMeasure.cellMetrics(textFont).charWidth should not be TestMeasure.cellMetrics(codeFont).charWidth
    snapshot.panelWidthPx shouldBe contentRect.width * TestMeasure.cellMetrics(codeFont).charWidth
    all(snapshot.visualLines.map(_.widthPx)) should be <= snapshot.panelWidthPx.toFloat
  }

  it should "wrap a prose pane on the terminal-cell grid, not a proportional pixel measurement, in TUI mode" in {
    // Same proportional-font fixture as "use the renderer's proportional wrapped snapshot for hit testing" above --
    // "i" measures narrower than the nominal cell width ('M') under a real proportional font, so a pixel-measured
    // wrap fits more of them per row than a terminal's fixed-width cell grid ever could. #1215-class bug: TUI mouse
    // hit-testing built this snapshot from AWT font-pixel metrics regardless of TUI mode, disagreeing with what the
    // terminal itself actually wrapped and drew.
    val state = stateWith(Buffer.fromString(bufferId, "i" * 200))
      .copy(runtime = AppState.initial.runtime.copy(capabilities = FrontendCapabilities.tui()))
    val size        = ViewportSize(80, 24)
    val cache       = MouseTargetCache.fromState(state, size, authoritativeScene)
    val snapshot    = cache.scene.textSnapshot(paneId).getOrElse(fail("expected prepared text snapshot"))
    val contentRect = cache.scene.paneLayouts(paneId).contentRect

    snapshot.usesMeasuredLayout shouldBe false
    snapshot.panelWidthPx shouldBe contentRect.width
    snapshot.visualLines.headOption.map(_.text.length) shouldBe Some(contentRect.width)
  }

  it should "give rendering the scene prepared by mouse targeting first" in {
    val state = stateWith(Buffer.fromString(bufferId, "alpha beta"))
    val size  = ViewportSize(80, 24)
    // Sharing this owner's caches between the render call and both assertions below is the point of the test
    // (#1677): a throwaway `TestMeasure.renderCaches()` passed only to `render` would leave its `authoritativeScene`
    // disconnected from the one this test checks against, so the assertion would hold regardless of whether
    // rendering actually reused mouse targeting's prepared scene.
    val caches = com.serenity.testkit.TestMeasure.renderCaches()
    val scene  = MouseTargetCache.fromState(state, size, caches.authoritativeScene).scene
    val codeFont =
      com.serenity.ui.fonts.FontLoader
        .previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Code)
    val textFont =
      com.serenity.ui.fonts.FontLoader
        .previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Prose)
    val surface = new com.serenity.MockRenderSurface(size.width, size.height)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      size,
      codeFont,
      textFont,
      TestMeasure.cellMetrics(codeFont),
      None,
      caches
    )

    MouseTargetCache.fromState(state, size, caches.authoritativeScene).scene should be theSameInstanceAs scene
  }

  it should "share the rendered scene with mouse targeting across a theme change" in {
    val baseState = stateWith(Buffer.fromString(bufferId, "alpha beta"))
    val state     = baseState
    val size      = ViewportSize(80, 24)
    val codeFont =
      com.serenity.ui.fonts.FontLoader
        .previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Code)
    val textFont =
      com.serenity.ui.fonts.FontLoader
        .previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Prose)
    val surface = new com.serenity.MockRenderSurface(size.width, size.height)
    // Sharing this owner's caches with the assertions below is the point of the test (#1677): rendering and mouse
    // targeting only ever share a prepared scene when they go through the *same* owner's `RenderCaches`, not because
    // some JVM-wide cache happens to be shared behind the scenes.
    val caches = com.serenity.testkit.TestMeasure.renderCaches()

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      size,
      codeFont,
      textFont,
      TestMeasure.cellMetrics(codeFont),
      None,
      caches
    )
    val renderedScene = MouseTargetCache.fromState(state, size, caches.authoritativeScene).scene

    val darkScene = MouseTargetCache
      .fromState(
        state.copy(persisted = state.persisted.copy(theme = com.serenity.ui.theme.Theme.dark)),
        size,
        caches.authoritativeScene
      )
      .scene
    // `should be theSameInstanceAs` infix (ScalaTest's own idiom for this exact check) is what -Werror's
    // not-declared-infix warning targets; `be(theSameInstanceAs(...))` is not an equivalent rewrite -- it silently
    // falls back to structural equality's failure path even when the two references are identical, so this stays a
    // plain `assert` on `eq` instead.
    assert(darkScene eq renderedScene, "expected mouse targeting to reuse rendering's prepared scene instance")
  }

  it should "change when layout-affecting content changes with line numbers enabled" in {
    val shortState = stateWith(Buffer.fromString(bufferId, "one"))
    val longState  = stateWith(Buffer.fromString(bufferId, (1 to 100).map(i => s"line $i").mkString("\n")))

    authoritativeScene.layoutKeyFor(shortState, ViewportSize(80, 24)) should not be
      authoritativeScene.layoutKeyFor(longState, ViewportSize(80, 24))
  }

  it should "invalidate prepared snapshots when font, typography, language, viewport, or rich text changes" in {
    val plainBuffer = Buffer.fromString(bufferId, "alpha beta")
    val buffer      = plainBuffer.copy(document = plainBuffer.document.copy(language = Some(LanguageId.Scala)))
    val state       = stateWith(buffer)
    val size        = ViewportSize(80, 24)
    val key         = authoritativeScene.layoutKeyFor(state, size)

    val fontChanged =
      stateWith(
        buffer,
        state.persisted.config.withFontConfig(state.persisted.config.editorConfig.fontConfig.copy(fontSize = 14.0f))
      )
    val languageChanged = stateWith(buffer.copy(document = buffer.document.copy(language = Some(LanguageId.Markdown))))
    val languageRemoved = stateWith(buffer.copy(document = buffer.document.copy(language = None)))
    val viewportChanged = stateWith(buffer.copy(viewport = buffer.viewport.copy(topVisualLine = 1)))
    val richTextChanged = stateWith(
      buffer.copy(richText =
        buffer.richText.copy(richTextDocument =
          Some(com.serenity.richtext.RichTextDocument.fromPlainText("alpha beta"))
        )
      )
    )

    List(fontChanged, languageChanged, languageRemoved, viewportChanged, richTextChanged).foreach { changed =>
      authoritativeScene.layoutKeyFor(changed, size) should not be key
    }
  }

  it should "invalidate scene geometry when text-area insets change" in {
    val state = stateWith(Buffer.fromString(bufferId, "alpha beta"))
    val size  = ViewportSize(80, 24)

    val insetState = state.copy(persisted =
      state.persisted.copy(config =
        state.persisted.config.withTextAreaInsets(TextAreaInsets.percent(0.2, 0.1, 0.1, 0.1))
      )
    )

    authoritativeScene.layoutKeyFor(insetState, size) should not be authoritativeScene.layoutKeyFor(state, size)
    MouseTargetCache.fromState(insetState, size, authoritativeScene).scene should not be theSameInstanceAs(
      MouseTargetCache.fromState(state, size, authoritativeScene).scene
    )
  }

  it should "invalidate scene composition when interface density changes" in {
    val state = stateWith(Buffer.fromString(bufferId, "alpha beta"))
    val size  = ViewportSize(80, 24)

    val spaciousState = state.copy(persisted =
      state.persisted.copy(config = state.persisted.config.withInterfaceDensity(InterfaceDensity.Spacious))
    )

    authoritativeScene.layoutKeyFor(spaciousState, size) should not be authoritativeScene.layoutKeyFor(state, size)
    MouseTargetCache.fromState(spaciousState, size, authoritativeScene).scene should not be theSameInstanceAs(
      MouseTargetCache.fromState(state, size, authoritativeScene).scene
    )
  }

  // Column-based document layout (issue #1338, Phase 1 regression): the authoritative scene shared by rendering and
  // mouse targeting was column-mode-blind -- it always laid the pane snapshot out at the pane's full width, so turning
  // on column mode had zero visible render effect. It must mirror `RendererPaneSetup.snapshotForBuffer`'s column branch
  // and wrap at the (narrower) column width whenever `columnModeEnabled && wordWrapEnabled`.
  it should "lay out the pane snapshot at the narrowed column width when column mode is active" in {
    // A wide pane with a small column target so the fitted column is genuinely narrower than the full pane -- a
    // paragraph long enough to wrap within a 20-cell column but not within the full pane.
    val columnConfig =
      AppConfig.default.withWordWrap(true).withColumnMode(true).withWrapColumn(WrapColumn.Cells(20))
    val buffer = Buffer.fromString(bufferId, (1 to 40).map(_ => "word").mkString(" "))
    val state  = stateWith(buffer, columnConfig)
    val size   = ViewportSize(200, 24)
    val cache  = MouseTargetCache.fromState(state, size, authoritativeScene)
    val codeFont =
      com.serenity.ui.fonts.FontLoader
        .previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Code)
    val snapshot    = cache.scene.textSnapshot(paneId).getOrElse(fail("expected prepared text snapshot"))
    val contentRect = cache.scene.paneLayouts(paneId).contentRect

    snapshot.panelWidthPx should be < (contentRect.width * TestMeasure.cellMetrics(codeFont).charWidth)
    all(snapshot.visualLines.map(_.widthPx)) should be <= snapshot.panelWidthPx.toFloat
    snapshot.visualLines.size should be > 1
  }

  // Multi-column e-reader layout (issue #1338, Phase 2 / slice 1): the scene must carry every column of the page, each
  // with its own x-origin in cells, so the renderer can paint them side by side.
  it should "carry one column-snapshot placement per fitted column with increasing x-offsets when column mode is active" in {
    val columnConfig =
      AppConfig.default.withWordWrap(true).withColumnMode(true).withWrapColumn(WrapColumn.Cells(20)).withColumnGap(2)
    // Abundant short lines so every fitted column fills regardless of how many rows a column holds -- otherwise a
    // document that runs out mid-page would legitimately yield fewer placements than columns fit, masking the count.
    val buffer = Buffer.fromString(bufferId, (0 until 2000).map(i => s"line-$i").mkString("\n"))
    val state  = stateWith(buffer, columnConfig)
    val size   = ViewportSize(200, 24)
    val cache  = MouseTargetCache.fromState(state, size, authoritativeScene)

    val placements  = cache.scene.columnSnapshotsFor(paneId)
    val contentRect = cache.scene.paneLayouts(paneId).contentRect
    val expectedColumns =
      LayoutEngine.columnCount(contentRect.width, columnTargetWidthCells = 20, columnGap = 2)

    assert(expectedColumns > 1, s"test setup expected a multi-column page, got $expectedColumns columns")
    placements.length shouldBe expectedColumns
    val columnIndices   = placements.map(_.columnIndex)
    val expectedIndices = (0 until expectedColumns).toList
    columnIndices shouldBe expectedIndices
    placements.head.xOffsetCells shouldBe 0
    // x-offsets strictly increase left-to-right and every later column starts past the previous one.
    val offsets       = placements.map(_.xOffsetCells)
    val sortedOffsets = offsets.sorted
    offsets shouldBe sortedOffsets
    placements.sliding(2).foreach {
      case Vector(left, right) => assert(right.xOffsetCells > left.xOffsetCells)
      case _                   => ()
    }
    // Column content flows column -> column: each later column's first buffer line follows the previous column's last.
    placements.sliding(2).foreach {
      case Vector(left, right) if left.snapshot.visualLines.nonEmpty && right.snapshot.visualLines.nonEmpty =>
        assert(right.snapshot.visualLines.head.bufferLine > left.snapshot.visualLines.last.bufferLine)
      case _ => ()
    }
  }

  it should "carry no column-snapshot placements when column mode is off" in {
    val plainConfig = AppConfig.default.withWordWrap(true).withColumnMode(false)
    val buffer      = Buffer.fromString(bufferId, (0 until 60).map(i => s"line-$i").mkString("\n"))
    val state       = stateWith(buffer, plainConfig)
    val size        = ViewportSize(200, 24)
    val cache       = MouseTargetCache.fromState(state, size, authoritativeScene)

    cache.scene.columnSnapshotsFor(paneId) shouldBe empty
    cache.scene.textSnapshot(paneId) should not be empty
  }

  it should "invalidate the scene key when column mode is toggled live" in {
    // The same buffer instance in both states, so the only thing that differs between them is `columnModeEnabled` --
    // `RopeIdentity`'s identity equality would otherwise make two separately-constructed "alpha beta" buffers differ
    // for an unrelated reason, masking whether the key actually tracks the column-mode toggle.
    val base      = AppConfig.default.withWordWrap(true).withWrapColumn(WrapColumn.Cells(20))
    val buffer    = Buffer.fromString(bufferId, "alpha beta")
    val columnOff = stateWith(buffer, base.withColumnMode(false))
    val columnOn  = stateWith(buffer, base.withColumnMode(true))
    val size      = ViewportSize(200, 24)

    authoritativeScene.layoutKeyFor(columnOff, size) should not be authoritativeScene.layoutKeyFor(columnOn, size)
    MouseTargetCache.fromState(columnOn, size, authoritativeScene).scene should not be theSameInstanceAs(
      MouseTargetCache.fromState(columnOff, size, authoritativeScene).scene
    )
  }

  // Count-driven columns (issue #1338, Phase 2 / slice 4): `columnCount` feeds `LayoutEngine.resolvedColumnCount`
  // just as `wrapColumn`/`columnGap` do, so a live change to it -- with target width and gap unchanged --
  // must also invalidate the cached scene, or the mouse-hit-testing/render scene silently keeps the old column count.
  it should "invalidate the scene key when the explicit column count is changed live" in {
    val base       = AppConfig.default.withWordWrap(true).withColumnMode(true).withWrapColumn(WrapColumn.Cells(20))
    val buffer     = Buffer.fromString(bufferId, "alpha beta")
    val autoCount  = stateWith(buffer, base.withColumnCount(None))
    val countThree = stateWith(buffer, base.withColumnCount(Some(3)))
    val size       = ViewportSize(200, 24)

    authoritativeScene.layoutKeyFor(autoCount, size) should not be authoritativeScene.layoutKeyFor(countThree, size)
    MouseTargetCache.fromState(countThree, size, authoritativeScene).scene should not be theSameInstanceAs(
      MouseTargetCache.fromState(autoCount, size, authoritativeScene).scene
    )
  }

  // Count-driven columns (issue #1338, Phase 2 / slice 4): `columnCount = Some(3)` on a pane wide enough to fit more
  // than 3 columns at the target width must still yield exactly 3 placements -- the explicit count pins the column
  // count rather than letting the pane's width decide it (Auto's behaviour, covered above).
  it should "carry exactly the pinned column count of placements when columnCount is set on a wide pane" in {
    val columnConfig =
      AppConfig.default
        .withWordWrap(true)
        .withColumnMode(true)
        .withWrapColumn(WrapColumn.Cells(20))
        .withColumnGap(2)
        .withColumnCount(Some(3))
    val buffer = Buffer.fromString(bufferId, (0 until 2000).map(i => s"line-$i").mkString("\n"))
    val state  = stateWith(buffer, columnConfig)
    val size   = ViewportSize(400, 24)
    val cache  = MouseTargetCache.fromState(state, size, authoritativeScene)

    val placements = cache.scene.columnSnapshotsFor(paneId)
    placements.length shouldBe 3
    placements.map(_.columnIndex) shouldBe List(0, 1, 2)
  }

  private def stateWithStartPage(selectedIndex: Int): AppState =
    val newSessionCommand = Command.typed(
      "startup.new-session",
      "Start a new session",
      com.serenity.command.CommandIntent.Session(com.serenity.command.SessionIntent.StartupNewSession)
    )
    val openFileCommand = Command.typed(
      "startup.open-file",
      "Open an existing file",
      com.serenity.command.CommandIntent.Session(com.serenity.command.SessionIntent.StartupOpenFile)
    )
    val openFolderCommand = Command.typed(
      "startup.open-folder",
      "Open an existing folder",
      com.serenity.command.CommandIntent.Session(com.serenity.command.SessionIntent.StartupOpenFolder)
    )
    val actions = List(
      StartupAction("new-session", "Start a new session", newSessionCommand),
      StartupAction("open-file", "Open a file", openFileCommand),
      StartupAction("open-folder", "Open a folder", openFolderCommand)
    )
    val page = StartupPage(title = "Welcome", actions = actions, selectedIndex = selectedIndex)
    val surface = UiSurface(
      SurfaceId("surface-0"),
      SurfaceContent.StartPage(page),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    AppState
      .empty(AppConfig.default)
      .copy(
        persisted = AppState.empty(AppConfig.default).persisted.copy(focus = Focus.Surface(surface.id)),
        runtime = AppState.empty(AppConfig.default).runtime.copy(uiSurfaces = List(surface))
      )

  it should "reuse the prepared scene when only the startup page's selected action changes" in {
    // #892: LayoutEngine.calculateFloatingSurfaceHeight/Width never read StartupPage content (height is
    // unconditionally maxHeight, width is content-independent), so selectedIndex must not defeat this cache --
    // otherwise every arrow-key press on the startup screen forces a full LayoutEngine.calculateLayoutWithUI
    // rebuild on the next mouse-hit-testing call, reintroducing the per-navigation stutter #932 already fixed
    // for the command palette's search text.
    val size     = ViewportSize(80, 24)
    val selected = stateWithStartPage(selectedIndex = 0)
    val moved    = stateWithStartPage(selectedIndex = 1)

    authoritativeScene.layoutKeyFor(selected, size) shouldBe authoritativeScene.layoutKeyFor(moved, size)
    MouseTargetCache.fromState(moved, size, authoritativeScene).scene should be theSameInstanceAs
      MouseTargetCache.fromState(selected, size, authoritativeScene).scene
  }

  private val commandPaletteBaseState =
    stateWith(Buffer.fromString(bufferId, "alpha beta"))

  private def stateWithCommandPalette(searchTerm: String, selectedIndex: Int = 0): AppState =
    val registry = CommandRegistry.default
    val runner = CommandRunner.empty
      .activate(registry, AppConfig.default)
      .copy(surface =
        CommandRunnerSurface.Palette(CommandPaletteState(searchTerm = searchTerm, selectedIndex = selectedIndex))
      )
    val surface = UiSurface(
      SurfaceId("command-runner"),
      SurfaceContent.CommandPalette(runner),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    commandPaletteBaseState.copy(
      persisted = commandPaletteBaseState.persisted.copy(focus = Focus.Surface(surface.id)),
      runtime = commandPaletteBaseState.runtime.copy(uiSurfaces = List(surface))
    )

  it should "reuse the prepared scene when only the command palette's search text changes" in {
    val size   = ViewportSize(80, 24)
    val typing = stateWithCommandPalette(searchTerm = "b")
    val more   = stateWithCommandPalette(searchTerm = "bl")

    authoritativeScene.layoutKeyFor(typing, size) shouldBe authoritativeScene.layoutKeyFor(more, size)
    MouseTargetCache.fromState(more, size, authoritativeScene).scene should be theSameInstanceAs
      MouseTargetCache.fromState(typing, size, authoritativeScene).scene
  }

  it should "reuse the prepared scene when only the command palette's selected row changes" in {
    val size     = ViewportSize(80, 24)
    val selected = stateWithCommandPalette(searchTerm = "", selectedIndex = 0)
    val moved    = stateWithCommandPalette(searchTerm = "", selectedIndex = 1)

    authoritativeScene.layoutKeyFor(selected, size) shouldBe authoritativeScene.layoutKeyFor(moved, size)
    MouseTargetCache.fromState(moved, size, authoritativeScene).scene should be theSameInstanceAs
      MouseTargetCache.fromState(selected, size, authoritativeScene).scene
  }

  // issue #1059: a drilled-in settings group now renders on the one `CommandPalette` surface, whose
  // `SurfaceGeometryKey` was already item-count-agnostic before this migration (see the "Verified against every
  // LayoutEngine consumer..." note on `SurfaceGeometryKey.from`'s `CommandPalette` case) -- there is no second
  // surface whose geometry cache key depends on submenu item count anymore, so the scene-reuse/invalidation
  // scenarios this used to cover no longer apply; "reuse the prepared scene when only the command palette's
  // selected row changes" above already exercises that same item-count-agnostic caching for the one surface.
