package com.serenity

import com.serenity.command.*
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, AppMode}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.OverlayViewModel
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class OverlayViewModelSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private def stateWithQuickInfo(text: String): AppState =
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)

    ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("peek"))
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("peek"),
            SurfaceContent.QuickInfo(text),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.AboveCursor),
            dismissOnMove = true
          )
        )
      )
    )

  "OverlayViewModel.fromState" should "derive an above-cursor quick-info overlay view from peek state" in {
    val state  = stateWithQuickInfo("List.map(f)")
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlays = OverlayViewModel.fromState(state, layout)

    overlays.aboveCursor shouldBe defined
    overlays.belowCursor shouldBe None

    val overlay = overlays.aboveCursor.get
    // Content with no bespoke composition of its own (`QuickInfo`) is still painted through one -- the generic
    // `RowsSurfaceComposition` this content no longer bypasses via a separate plain-rows field (issue #1683).
    overlay.composition.toList.flatMap(_.paintBoxes).flatMap(_.text) shouldBe List("List.map(f)")
    overlay.rect shouldBe layout.aboveCursorOverlayRect.get
    overlay.contentRect shouldBe Some(
      SurfaceFrameLayout.forContent(overlay.rect, state.runtime.uiSurfaces.head.content).contentRect
    )
    // Composed via the generic `RowsSurfaceComposition` adapter (no bespoke `*SurfaceComposition` of its own), so
    // `contentRowSlots` recovers real row slots from it (issue #1683).
    overlay.contentRowSlots.map(_.kind) shouldBe List(SurfaceContentRowKind.Item(0))
  }

  it should "derive a below-cursor modal overlay view from unified floating surfaces" in {
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("modal"))
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("modal"),
            SurfaceContent.ModalWorkflow(Modal.TextPrompt(TextPrompt.gotoLine("42"))),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlays = OverlayViewModel.fromState(state, layout)

    overlays.belowCursor shouldBe defined

    val overlay = overlays.belowCursor.get
    // Content is painted entirely from `ModalSurfaceComposition` (issue #819); `ModalSurfaceCompositionSpec` covers
    // the text prompt's actual paint content in detail.
    overlay.composition shouldBe defined
    overlay.composition.get.paintBoxes.flatMap(_.text) should contain("Go to line 42")
    overlay.rect shouldBe layout.belowCursorOverlayRect.get
  }

  it should "space command palette item slots without spacing other overlay content" in {
    val buffer =
      Buffer.fromString(bufferId, "one\ntwo\nthree").copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane   = EditorPane.withBuffer(paneId, bufferId)
    val runner = CommandRunner.empty.activate(CommandRegistry.default, AppConfig.conventional)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        config = AppConfig.conventional.withCommandRunnerItemGapRows(Some(1)),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("command-runner"))
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout  = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))
    val overlay = OverlayViewModel.fromState(state, layout).belowCursor.getOrElse(fail("Expected command overlay"))

    // Content is painted entirely from `CommandRunnerSurfaceComposition` (issue #819, slice 2); item row spacing is
    // read from its paint boxes, not the plain-rows `contentRowSlots` path this content no longer populates.
    overlay.itemGapRows shouldBe 1
    // `CommandRunnerSurfaceComposition` is a bespoke composition, never the generic `RowsSurfaceComposition` adapter
    // -- `contentRowSlots` must stay empty even though the composition itself carries real Item/ActionItem paint
    // boxes (issue #1683 regression: it must not be reverse-engineered from paint boxes that adapter never built).
    overlay.composition.toList.flatMap(_.paintBoxes) should not be empty
    overlay.contentRowSlots shouldBe empty
    overlay.composition.toList
      .flatMap(_.paintBoxes)
      .filter(_.focusId.isDefined)
      .map(_.rect.y)
      .sliding(2)
      .foreach {
        // A two-line row is 3 cells on a surface that draws in pixels, then the 1-row gap.
        case List(first, second) => second - first shouldBe 4
        case _                   => ()
      }
  }

  it should "derive a focused find overlay view beneath the active cursor" in {
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("find"))
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("find"),
            SurfaceContent.ModalWorkflow(Modal.Find(TextField.of("two"), Vector(FindResult(1, 0)), 0)),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlays = OverlayViewModel.fromState(state, layout)
    val overlay  = overlays.belowCursor.getOrElse(fail("Expected find overlay"))

    // Content is painted entirely from `ModalSurfaceComposition` (issue #819); `ModalSurfaceCompositionSpec` covers
    // `Modal.Find`'s actual paint content in detail.
    overlay.rect shouldBe layout.belowCursorOverlayRect.get
    overlay.composition shouldBe defined
    overlay.composition.toList.flatMap(_.hitRegions).map(_.semanticLabel) shouldBe List("Find", "1. 2:1")
  }

  it should "allocate spaced framed rows for a context menu at compact density" in {
    val save = Command.typed("save", "Save file", CommandIntent.File(FileIntent.SaveCurrentFile), label = "Save")
    val find = Command.typed("find", "Find text", CommandIntent.Edit(EditIntent.FindInCurrentFile), label = "Find")
    val menu = ContextMenu(
      title = "editor",
      targetFocus = Focus.EditorPane(paneId),
      items = List(
        ContextMenuItem.running(save.name, save.label, save),
        ContextMenuItem.running(find.name, find.label, find)
      ),
      selectedIndex = 0
    )
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        config = AppConfig.conventional
          .withInterfaceDensity(com.serenity.config.InterfaceDensity.Compact)
          .withCommandRunnerItemGapRows(Some(1)),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("context-menu"))
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("context-menu"),
            SurfaceContent.ContextMenu(menu),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlays = OverlayViewModel.fromState(state, layout)
    val overlay  = overlays.belowCursor.getOrElse(fail("Expected context menu overlay"))

    overlay.rect.height shouldBe SurfaceFrameLayout.frameHeightForItemRows(
      itemRows = 2,
      hasHeader = true,
      hasFooter = true,
      itemGapRows = 1
    )
    // Content is painted entirely from `ContextMenuSurfaceComposition` (issue #819, slice 2); row layout is read from
    // its paint boxes, not the plain-rows `contentRowSlots` path this content no longer populates.
    val composition = overlay.composition.getOrElse(fail("Expected a context menu composition"))
    composition.paintBoxes.map(_.kind) shouldBe List(
      SurfacePaintKind.Text,
      SurfacePaintKind.ActionItem,
      SurfacePaintKind.ActionItem,
      SurfacePaintKind.Text
    )
  }

  it should "derive an interactive command palette view with cursor and selected row metadata" in {
    val commands = List(
      Command.typed("open", "Open file", CommandIntent.File(FileIntent.OpenFile)),
      Command.typed("close", "Close current file", CommandIntent.File(FileIntent.CloseCurrentFile))
    )
    val registry = CommandRegistry(commands)
    val runner = CommandRunner.empty
      .activate(registry, AppConfig.conventional)
      .updateSearchTerm("op")(using registry)
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("command-runner"))
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlays = OverlayViewModel.fromState(state, layout)
    val overlay  = overlays.belowCursor.getOrElse(fail("Expected command runner overlay"))

    // Content is painted entirely from `CommandRunnerSurfaceComposition` (issue #819, slice 2); header/row text and
    // selection are read from its paint boxes, not the plain-rows `header`/`rows` fields this content no longer
    // populates.
    val composition = overlay.composition.getOrElse(fail("Expected a command palette composition"))
    val header      = composition.paintBoxes.headOption.getOrElse(fail("Expected a header box"))
    header.text shouldBe Some("search: op")
    header.cursorOffset shouldBe Some("search: op".length)

    val itemBoxes = composition.paintBoxes.filter(_.focusId.isDefined)
    itemBoxes.exists(_.selected) shouldBe true
    itemBoxes.headOption.flatMap(_.text).exists(_.contains("Open file")) shouldBe true
  }

  // Renamed from "should skip inactive command palettes so closed overlays do not linger" (issue #819, slice 2):
  // `CommandPalette` is now unconditionally composed the same way `ModalWorkflow`/`ContextMenu`/`TabBar` already are
  // (`OverlayViewModel.isComposedContent`), so a *present* palette surface always yields an overlay view regardless of
  // `CommandRunner.isActive` -- matching every other composed surface kind, none of which gate on an inner "is this
  // really active" flag either. "Closed overlays do not linger" is still true in production: dismissing the command
  // runner removes its `UiSurface` from `state.runtime.uiSurfaces` entirely (`AppEventReducer`'s `ToggleCommandRunner`
  // handling), so an inactive-but-present palette surface, as constructed here, is a shape the reducers never actually
  // produce. What this test still pins down: even in that shape, an inactive runner's composition paints only its
  // (empty) header shell -- no selectable items or actions -- so nothing interactive leaks through.
  it should "paint only a header shell, no items, for a command palette whose runner is inactive" in {
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(CommandRunner.empty),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlays = OverlayViewModel.fromState(state, layout)
    val overlay  = overlays.belowCursor.getOrElse(fail("Expected a command palette overlay"))

    overlay.composition.toList.flatMap(_.paintBoxes).flatMap(_.focusId) shouldBe Nil
    overlay.composition.toList.flatMap(_.hitRegions) shouldBe Nil
  }

  it should "prefer the focused modal surface over earlier below-cursor floating surfaces" in {
    val commands = List(
      Command.typed("open", "Open file", CommandIntent.File(FileIntent.OpenFile))
    )
    val registry = CommandRegistry(commands)
    val runner = CommandRunner.empty
      .activate(registry, AppConfig.conventional)
      .updateSearchTerm("op")(using registry)
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("file-modal"))
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          ),
          UiSurface(
            SurfaceId("file-modal"),
            SurfaceContent.ModalWorkflow(
              Modal.FileWorkflow(
                FileWorkflowState(
                  mode = FileWorkflowMode.Open,
                  filename = "notes.scala",
                  path = "/tmp/project"
                )
              )
            ),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlays = OverlayViewModel.fromState(state, layout)
    val overlay  = overlays.belowCursor.getOrElse(fail("Expected focused modal overlay"))

    // Content is painted entirely from `ModalSurfaceComposition` (issue #819); its presence for the `filename`/`path`
    // focus targets confirms the file-workflow surface -- not the command runner's search -- was picked.
    val focusIds = overlay.composition.toList.flatMap(_.paintBoxes).flatMap(_.focusId)
    focusIds should contain(SurfaceFocusId("filename"))
    focusIds should contain(SurfaceFocusId("path"))
  }

  it should "attach the shared close workflow composition to a modal overlay" in {
    val surfaceId = SurfaceId("close-modal")
    val workflow  = CloseWorkflowState(CloseScope.Current, BufferId(0), "notes.scala")
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        focus = Focus.Modal
      ),
      runtime = ChromeOn.initial.runtime.copy(
        modalStack = List(ModalDialog(surfaceId, Modal.Confirm(workflow.prompt), ModalPlacement.Centered))
      )
    )
    val scene   = UiSceneSnapshot.from(state, ViewportSize(80, 24))
    val overlay = OverlayViewModel.fromState(state, scene).modal.lastOption.getOrElse(fail("Expected modal overlay"))

    overlay.composition.map(_.focusOrder) shouldBe Some(
      List(
        SurfaceFocusId(ClosePromptFixtures.SaveChoice.value),
        SurfaceFocusId(ClosePromptFixtures.DiscardChoice.value),
        SurfaceFocusId(ClosePromptFixtures.CancelChoice.value)
      )
    )
  }

  it should "stack the contextual toolbar above the command runner beneath the cursor" in {
    val commands = List(
      Command.typed("open", "Open file", CommandIntent.File(FileIntent.OpenFile))
    )
    val registry = CommandRegistry(commands)
    val runner = CommandRunner.empty
      .activate(registry, AppConfig.conventional)
      .updateSearchTerm("op")(using registry)
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("command-runner")),
        config = AppConfig.conventional.withUiElementGap(Some(0.25)).withAppMode(AppMode.Prose)
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("contextual-toolbar"),
            SurfaceContent.ContextualToolbar(ContextualToolbarState()),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          ),
          UiSurface(
            SurfaceId("command-runner"),
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlays = OverlayViewModel.fromState(state, layout)
    val stack    = overlays.belowCursorStack

    stack should have size 2
    // Content is painted entirely from `ContextualToolbarSurfaceComposition` (issue #819, slice 3); row segments are
    // read from its paint boxes, not the plain-rows `rows` field this content no longer populates.
    stack.head.composition.toList
      .flatMap(_.paintBoxes)
      .flatMap(_.segments)
      .exists(_.text.contains("Bold")) shouldBe true
    stack.head.itemGapRows shouldBe 0.25
    // `stack(1)` is the command palette, painted entirely from `CommandRunnerSurfaceComposition` (issue #819, slice
    // 2) -- its header text is read from the composition's paint boxes, not the plain-rows `header` field.
    stack(1).composition.toList.flatMap(_.paintBoxes).headOption.flatMap(_.text) shouldBe Some("search: op")
    stack.head.rect.y should be < stack(1).rect.y
  }

  it should "resolve a TabBar surface's composition through the same compositionFor dispatch as every other composed surface (issues #1075/#1076)" in {
    val buffer = Buffer
      .fromString(bufferId, "one\ntwo\nthree")
      .copy(editing = EditingState(List(CursorPosition(1, 2))))
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val entries = List(
      TabListEntry(BufferId(1), "one.txt", isDirty = false),
      TabListEntry(BufferId(2), "two.txt", isDirty = true)
    )
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("tab-bar"))
      ),
      runtime = ChromeOn.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("tab-bar"),
            SurfaceContent.TabBar(entries, activeBufferId = Some(BufferId(2))),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val layout = LayoutEngine.calculateLayout(state, ViewportSize(100, 24))

    val overlay = OverlayViewModel.fromState(state, layout).belowCursor.getOrElse(fail("Expected a tab bar overlay"))

    overlay.composition shouldBe defined
    val composition = overlay.composition.get
    composition.paintBoxes.head.layout shouldBe SurfacePaintLayout.Distributed
    composition.hitRegions.map(_.focusId) shouldBe entries.map(e => TabBarSurfaceComposition.focusId(e.bufferId))
  }

  it should "paint the always-visible tab strip end to end once 2+ buffers are open, using the reserved layout row (issue #1074/#1075/#1076/#1077)" in {
    val firstBuffer  = Buffer.fromString(BufferId(0), "one")
    val secondBuffer = Buffer.fromString(BufferId(1), "two")
    val pane         = EditorPane.withBuffer(paneId, BufferId(0))
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(firstBuffer.id -> firstBuffer, secondBuffer.id -> secondBuffer),
        bufferOrder = List(firstBuffer.id, secondBuffer.id),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId)
      )
    )
    val viewportSize = ViewportSize(100, 24)
    val layout       = LayoutEngine.calculateLayout(state, viewportSize)

    val overlays = OverlayViewModel.fromState(state, layout)
    val tabBar   = overlays.tabBar.getOrElse(fail("Expected a tab bar overlay once 2+ buffers are open"))

    tabBar.rect shouldBe layout.tabBarRect.getOrElse(fail("expected a reserved tab bar rect"))
    tabBar.surfaceId shouldBe Some(UiSurface.TabBarSurfaceId)
    tabBar.composition shouldBe defined
    val composition = tabBar.composition.get
    composition.paintBoxes.head.layout shouldBe SurfacePaintLayout.Distributed
    composition.hitRegions.map(_.semanticLabel) shouldBe List(firstBuffer.id, secondBuffer.id).map(id =>
      TabListContent.build(state).entries.find(_.bufferId == id).map(_.title).getOrElse(fail("missing tab entry"))
    )
  }

  it should "carry no tab bar overlay with only a single buffer open" in {
    val overlays = OverlayViewModel.fromState(
      ChromeOn.initial,
      LayoutEngine.calculateLayout(ChromeOn.initial, ViewportSize(100, 24))
    )

    overlays.tabBar shouldBe None
  }
