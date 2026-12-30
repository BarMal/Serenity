package com.serenity

import com.serenity.command.{CommandRunner, FileIntent, SessionCommands}
import com.serenity.config.{AppMode, InterfaceDensity}
import com.serenity.rope.Balance
import com.serenity.session.SessionId
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import com.serenity.ui.accessibility.{AccessibilityRole, AccessibilitySnapshot}
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AccessibilityModelSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val viewport = ViewportSize(100, 30)

  "AccessibilitySnapshot" should "expose stable document and startup action semantics" in {
    val surfaceId = SurfaceId("startup")
    val page = StartupPage(
      "Welcome to Serenity",
      actions = List(
        StartupAction(
          "new-document",
          "New document",
          com.serenity.command.Command.typed(
            "new-document",
            "New document",
            com.serenity.command.CommandIntent.File(FileIntent.NewFile),
            com.serenity.command.CommandCategory.File
          )
        )
      )
    )
    val initialState = AppState.initial(ChromeOn.config)
    val state = initialState.copy(
      persisted = initialState.persisted.copy(focus = Focus.Surface(surfaceId)),
      runtime = initialState.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            surfaceId,
            SurfaceContent.StartPage(page),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val snapshot = AccessibilitySnapshot.from(state, viewport)

    snapshot.nodes.find(_.id == "pane:0").map(_.role) shouldBe Some(AccessibilityRole.Document)
    snapshot.nodes.find(_.id == "surface:startup/action:new-document").map(_.role) shouldBe Some(
      AccessibilityRole.Button
    )
    snapshot.focused.map(_.id) shouldBe Some("surface:startup/action:new-document")
  }

  it should "announce a focus change once while ignoring unchanged editor state" in {
    val before    = AccessibilitySnapshot.from(AppState.initial(ChromeOn.config), viewport)
    val surfaceId = SurfaceId("outline")
    val docked =
      DockedPanelFixtures.dock(
        AppState.initial(ChromeOn.config),
        surfaceId,
        SurfaceContent.Outline(Nil),
        PanelPosition.Left,
        20
      )
    val afterState = docked.copy(persisted = docked.persisted.copy(focus = Focus.Surface(surfaceId)))

    val after = AccessibilitySnapshot.from(afterState, viewport, Some(before))

    after.announcements.map(_.message) should contain("Outline")
  }

  it should "reserve larger pointer targets outside compact density" in {
    AccessibilitySnapshot.minimumTargetRows(InterfaceDensity.Compact) shouldBe 1
    AccessibilitySnapshot.minimumTargetRows(InterfaceDensity.Comfortable) shouldBe 2
    AccessibilitySnapshot.minimumTargetRows(InterfaceDensity.Spacious) shouldBe 2
  }

  it should "expose visible context-menu actions through their rendered row slots" in {
    val surfaceId = SurfaceId("menu")
    val command = com.serenity.command.Command.typed(
      "save",
      "Save",
      com.serenity.command.CommandIntent.File(FileIntent.SaveCurrentFile),
      com.serenity.command.CommandCategory.File
    )
    val menu = ContextMenu(
      "Editor",
      Focus.EditorPane(PaneId(0)),
      List(
        ContextMenuItem.running("save", "Save", command),
        ContextMenuItem.running("save-as", "Save As", command),
        ContextMenuItem.running("close", "Close", command)
      ),
      selectedIndex = 1
    )
    val initialState = AppState.initial(ChromeOn.config)
    val state = initialState.copy(
      persisted = initialState.persisted.copy(focus = Focus.Surface(surfaceId)),
      runtime = initialState.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            surfaceId,
            SurfaceContent.ContextMenu(menu),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val controls =
      AccessibilitySnapshot.from(state, ViewportSize(40, 10)).nodes.filter(_.id.startsWith("surface:menu/item:"))

    // A context menu item's target is its own one row at the default density (#2389), so the slots are adjacent.
    controls.map(_.name) shouldBe List("Save", "Save As", "Close")
    controls.map(_.bounds.y).distinct.size shouldBe controls.size
    controls.map(_.bounds.height).distinct shouldBe List(1)
    controls.map(_.bounds.y).sliding(2).collect { case Seq(a, b) => b - a }.toList.distinct shouldBe List(1)
    controls.find(_.name == "Save As").exists(_.focused) shouldBe true
    controls.map(_.enabled).distinct shouldBe List(true)
    controls.map(_.checked).distinct shouldBe List(None)
  }

  it should "say which menu items are disabled and which are on or off" in {
    val surfaceId = SurfaceId("menu")
    val command = com.serenity.command.Command.typed(
      "wrap",
      "Wrap",
      com.serenity.command.CommandIntent.File(FileIntent.SaveCurrentFile),
      com.serenity.command.CommandCategory.File
    )
    val menu = ContextMenu(
      "View",
      Focus.EditorPane(PaneId(0)),
      List(
        ContextMenuItem.running("wrap", "Word wrap", command).copy(checked = Some(true)),
        ContextMenuItem.running("undo", "Undo", command).copy(enabled = false)
      )
    )
    val initialState = AppState.initial(ChromeOn.config)
    val state = initialState.copy(runtime =
      initialState.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            surfaceId,
            SurfaceContent.ContextMenu(menu),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val controls =
      AccessibilitySnapshot.from(state, ViewportSize(40, 10)).nodes.filter(_.id.startsWith("surface:menu/item:"))
    controls.map(node => (node.name, node.enabled, node.checked)) shouldBe
      List(("Word wrap", true, Some(true)), ("Undo", false, None))
  }

  it should "mark a submenu row as one that opens a menu, and whether that menu is open" in {
    val session = ContextMenuItem(
      "session",
      "Session",
      ContextMenuAction.Open(
        List(
          ContextMenuItem("save", "Save Session", ContextMenuAction.Inert)
        )
      )
    )
    val menu = ContextMenu(
      "File",
      Focus.EditorPane(PaneId(0)),
      List(ContextMenuItem("new", "New", ContextMenuAction.Inert), session),
      1
    )
    val initialState = AppState.initial(ChromeOn.config)
    val closed = initialState.copy(runtime =
      initialState.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            ContextMenuChain.RootId,
            SurfaceContent.ContextMenu(menu),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    def expandedIn(state: AppState) =
      AccessibilitySnapshot
        .from(state, ViewportSize(60, 16))
        .nodes
        .filter(_.id.startsWith("surface:context-menu/item:"))
        .map(node => node.name -> node.expanded)
    expandedIn(closed) shouldBe List("New" -> None, "Session" -> Some(false))
    val open = ContextMenuChain.openedFromLeaf(closed).getOrElse(fail("expected the submenu"))
    expandedIn(open) shouldBe List("New" -> None, "Session" -> Some(true))
  }

  it should "expose find and replace workflow fields and actions" in {
    val surfaceId    = SurfaceId("replace")
    val initialState = AppState.initial(ChromeOn.config)
    val state = initialState.copy(
      persisted = initialState.persisted.copy(focus = Focus.Surface(surfaceId)),
      runtime = initialState.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            surfaceId,
            SurfaceContent.ModalWorkflow(
              Modal.ReplaceWorkflow(ReplaceWorkflowState(findText = "before", replacementText = "after"))
            ),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val controls = AccessibilitySnapshot.from(state, viewport).nodes.filter(_.id.startsWith("surface:replace/control:"))

    controls.map(node => node.name -> node.role) should contain allOf (
      "Find"         -> AccessibilityRole.TextField,
      "Replace"      -> AccessibilityRole.TextField,
      "Replace Next" -> AccessibilityRole.Button,
      "Replace All"  -> AccessibilityRole.Button
    )
  }

  /** The close prompt with "Close Anyway" highlighted. */
  private val closeOnDiscard: ConfirmPrompt =
    val prompt = ConfirmPrompt.closeUnsaved("notes.scala")
    prompt.copy(choices = prompt.choices.select(1, prompt.choices.items.size))

  it should "derive every modal control from its resolved composition" in {
    val cases = List(
      SurfaceId("goto") -> Modal.TextPrompt(TextPrompt.gotoLine("42")),
      SurfaceId("picker") -> Modal.ListPicker(
        ListPicker.of(
          "Open session",
          List(
            ListChoice("Draft", None, SessionCommands.openNamedSession(SessionId("draft")))
          ),
          "No saved sessions"
        )
      ),
      SurfaceId("find") -> Modal
        .Find(TextField.of("needle"), Vector(FindResult(1, 2), FindResult(4, 5)), currentIndex = 1),
      SurfaceId("file") -> Modal.FileWorkflow(
        FileWorkflowState(
          mode = FileWorkflowMode.SaveAs,
          filename = "notes.scala",
          path = "/tmp/project",
          activeField = FileWorkflowField.Path,
          suggestions = List(FileWorkflowSuggestion("/tmp/project", isDirectory = true)),
          selectedSuggestionIndex = 0
        )
      ),
      SurfaceId("replace") -> Modal.ReplaceWorkflow(
        ReplaceWorkflowState(
          findText = "before",
          replacementText = "after",
          activeField = ReplaceWorkflowField.ReplaceWith,
          selectedAction = ReplaceWorkflowAction.ReplaceAll,
          selectedScope = ReplaceWorkflowScope.Selection
        )
      ),
      SurfaceId("close") -> Modal.Confirm(closeOnDiscard)
    )

    def isBlockingModal(modal: Modal): Boolean = modal match
      case Modal.Confirm(prompt) => prompt.blocking
      case _: Modal.FileWorkflow => true
      case _                     => false

    cases.foreach {
      case (surfaceId, modal) =>
        val initialState = AppState.initial(ChromeOn.config)
        val state =
          if isBlockingModal(modal) then
            initialState.copy(
              persisted = initialState.persisted.copy(focus = Focus.Modal),
              runtime = initialState.runtime.copy(
                modalStack = List(ModalDialog(surfaceId, modal, ModalPlacement.Centered)),
                viewportSize = Some(viewport)
              )
            )
          else
            initialState.copy(
              persisted = initialState.persisted.copy(focus = Focus.Surface(surfaceId)),
              runtime = initialState.runtime.copy(
                uiSurfaces = List(
                  UiSurface(
                    surfaceId,
                    SurfaceContent.ModalWorkflow(modal),
                    SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
                  )
                ),
                viewportSize = Some(viewport)
              )
            )
        val snapshot = AccessibilitySnapshot.from(state, viewport)
        val frame =
          snapshot.nodes.find(_.id == s"surface:${surfaceId.value}").map(_.bounds).getOrElse(fail("Expected modal"))
        val plan = ModalSurfaceComposition
          .forModal(modal, frame, SurfaceFrameLayout.minimumTargetRows(state.persisted.config.interfaceDensity))
          .getOrElse(fail("Expected composition"))
        val controls = snapshot.nodes.filter(_.id.startsWith(s"surface:${surfaceId.value}/control:"))

        controls.map(_.id) shouldBe plan.hitRegions.map(hit =>
          s"surface:${surfaceId.value}/control:${hit.focusId.value}"
        )
        controls.map(_.name) shouldBe plan.hitRegions.map(_.semanticLabel)
        controls.map(_.role) shouldBe plan.hitRegions.map { hit =>
          plan.paintBoxes.find(_.focusId.contains(hit.focusId)).map(_.kind) match
            case Some(SurfacePaintKind.TextInput) => AccessibilityRole.TextField
            case _                                => AccessibilityRole.Button
        }
        controls.map(_.bounds) shouldBe plan.hitRegions.map { hit =>
          LayoutRect(hit.rect.x.toInt, hit.rect.y.toInt, hit.rect.width.toInt, hit.rect.height.toInt)
        }
        controls.map(_.selected) shouldBe plan.hitRegions.map { hit =>
          plan.paintBoxes.find(_.focusId.contains(hit.focusId)).exists(_.selected)
        }
    }
  }

  /** Regression cover for #1527: the file workflow modal's header (its `operationLabel`, "Open" or "Save As") was never
    * announced to accessibility tooling at all -- it carries no `focusId`, and `modalControls` only ever emitted nodes
    * for interactive hit regions, so a non-interactive heading fell through with no representation whatsoever.
    */
  it should "expose the Open dialog's heading in the accessibility tree with the Heading role" in {
    val surfaceId = SurfaceId("open-file")
    val workflow = OpenFileWorkflowState(
      path = "/tmp/project",
      activeField = FileWorkflowField.Path
    )
    val initialState = AppState.initial(ChromeOn.config)
    val state = initialState.copy(
      persisted = initialState.persisted.copy(focus = Focus.Modal),
      runtime = initialState.runtime.copy(
        modalStack = List(ModalDialog(surfaceId, Modal.FileWorkflow(workflow), ModalPlacement.Centered)),
        viewportSize = Some(viewport)
      )
    )

    val snapshot = AccessibilitySnapshot.from(state, viewport)
    val heading  = snapshot.nodes.find(_.id == s"surface:${surfaceId.value}/heading")

    heading.map(_.role) shouldBe Some(AccessibilityRole.Heading)
    heading.map(_.name) shouldBe Some("Open")
  }

  it should "expose only the top modal and its controls while a modal is active" in {
    val floatingId   = SurfaceId("runner")
    val modalId      = SurfaceId("replace")
    val initialState = AppState.initial(ChromeOn.config)
    val state = initialState.copy(
      persisted = initialState.persisted.copy(focus = Focus.Modal),
      runtime = initialState.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            floatingId,
            SurfaceContent.CommandPalette(CommandRunner.empty),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        ),
        modalStack = List(ModalDialog(modalId, Modal.ReplaceWorkflow(ReplaceWorkflowState()), ModalPlacement.Centered))
      )
    )

    val nodes = AccessibilitySnapshot.from(state, viewport).nodes

    nodes.map(_.id) should contain(s"surface:${modalId.value}")
    nodes.map(_.id) should contain(s"surface:${modalId.value}/control:find")
    nodes.map(_.id) should not contain "pane:0"
    nodes.exists(_.id.startsWith(s"surface:${floatingId.value}")) shouldBe false
  }

  it should "expose the close prompt's actions with rendered bounds and selection" in {
    val surfaceId    = SurfaceId("close")
    val initialState = AppState.initial(ChromeOn.config)
    val state = initialState.copy(
      persisted = initialState.persisted.copy(focus = Focus.Modal),
      runtime = initialState.runtime.copy(
        modalStack = List(ModalDialog(surfaceId, Modal.Confirm(closeOnDiscard), ModalPlacement.Centered)),
        viewportSize = Some(viewport)
      )
    )

    val snapshot      = AccessibilitySnapshot.from(state, viewport)
    val controls      = snapshot.nodes.filter(_.id.startsWith(s"surface:${surfaceId.value}/control:"))
    val surfaceBounds = snapshot.nodes.find(_.id == s"surface:${surfaceId.value}").map(_.bounds).get
    val plan = ModalSurfaceComposition
      .forModal(
        Modal.Confirm(closeOnDiscard),
        surfaceBounds,
        SurfaceFrameLayout.minimumTargetRows(state.persisted.config.interfaceDensity)
      )
      .getOrElse(fail("Expected the close prompt composition"))

    controls.map(node => node.name -> node.role) shouldBe List(
      "Save"         -> AccessibilityRole.Button,
      "Close Anyway" -> AccessibilityRole.Button,
      "Cancel"       -> AccessibilityRole.Button
    )
    controls.map(_.selected) shouldBe List(false, true, false)
    controls.map(_.focused) shouldBe List(false, true, false)
    controls.map(_.bounds) shouldBe plan.hitRegions.map { hit =>
      LayoutRect(hit.rect.x.toInt, hit.rect.y.toInt, hit.rect.width.toInt, hit.rect.height.toInt)
    }
  }

  it should "keep the close prompt's accessibility controls inside a constrained modal" in {
    val surfaceId           = SurfaceId("close-constrained")
    val workflow            = CloseWorkflowState(CloseScope.Current, BufferId(0), "notes.scala")
    val constrainedViewport = ViewportSize(40, 4)
    val initialState        = AppState.initial(ChromeOn.config)
    val state = initialState.copy(
      persisted = initialState.persisted.copy(focus = Focus.Modal),
      runtime = initialState.runtime.copy(
        modalStack = List(ModalDialog(surfaceId, Modal.Confirm(workflow.prompt), ModalPlacement.Centered)),
        viewportSize = Some(constrainedViewport)
      )
    )

    val snapshot = AccessibilitySnapshot.from(state, constrainedViewport)
    val modal    = snapshot.nodes.find(_.id == s"surface:${surfaceId.value}").getOrElse(fail("Expected modal"))
    val controls = snapshot.nodes.filter(_.id.startsWith(s"surface:${surfaceId.value}/control:"))

    controls.map(_.name) shouldBe List("Save", "Close Anyway", "Cancel")
    controls.foreach(control => modal.bounds.containsRect(control.bounds) shouldBe true)
  }

  it should "align wrapped toolbar accessibility bounds with rendered row slots" in {
    val surfaceId = SurfaceId("toolbar")
    val bufferId  = BufferId(42)
    val paneId    = PaneId(0)
    val buffer =
      Buffer.fromString(bufferId, "toolbar").copy(editing = EditingState(List(CursorPosition(0, 0))))
    val toolbarState = ContextualToolbarState()
    val initialState = AppState.initial(ChromeOn.config)
    val state = initialState.copy(
      persisted = initialState.persisted.copy(
        config = ChromeOn.config.withUiElementGap(Some(1)).withAppMode(AppMode.Prose),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        )
      ),
      runtime = initialState.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            surfaceId,
            SurfaceContent.ContextualToolbar(toolbarState),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )

    val snapshot = AccessibilitySnapshot.from(state, ViewportSize(20, 28))
    val frame = snapshot.nodes
      .find(_.id == s"surface:${surfaceId.value}")
      .map(_.bounds)
      .getOrElse(fail("Expected toolbar surface"))
    val rows =
      ContextualToolbarLayout.rowGroups(ContextualToolbar.itemsFor(state), frame.width - 2, toolbarState.displayMode)
    val expectedRows = SurfaceFrameLayout
      .forContent(frame, SurfaceContent.ContextualToolbar(toolbarState))
      .contentRowSlots(rows.size, hasHeader = false, hasFooter = false, itemGapRows = 1, itemTargetRows = 2)
      .collect { case SurfaceContentRowSlot(SurfaceContentRowKind.Item(_), y) => y }
    val controls = snapshot.nodes.filter(_.id.startsWith(s"surface:${surfaceId.value}/item:"))

    controls.map(_.bounds.y).distinct shouldBe expectedRows
    controls.map(_.bounds.height).distinct shouldBe List(2)
  }

  it should "announce changed command and modal validation status once" in {
    val runnerId = SurfaceId("runner")
    val modalId  = SurfaceId("replace-status")
    val baseline = AppState
      .initial(ChromeOn.config)
      .copy(
        runtime = AppState
          .initial(ChromeOn.config)
          .runtime
          .copy(
            uiSurfaces = List(
              UiSurface(
                runnerId,
                SurfaceContent.CommandPalette(CommandRunner.empty.copy(statusMessage = Some("Invalid command"))),
                SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
              )
            )
          )
      )
    val first    = AccessibilitySnapshot.from(baseline, viewport)
    val repeated = AccessibilitySnapshot.from(baseline, viewport, Some(first))
    val changed = AccessibilitySnapshot.from(
      baseline.copy(runtime = baseline.runtime.copy(uiSurfaces = baseline.runtime.uiSurfaces.map {
        case surface if surface.id == runnerId =>
          surface.copy(content =
            SurfaceContent.CommandPalette(CommandRunner.empty.copy(statusMessage = Some("Unknown command")))
          )
        case surface => surface
      })),
      viewport,
      Some(first)
    )

    val modalSnapshot = AccessibilitySnapshot.from(
      baseline.copy(runtime =
        baseline.runtime.copy(uiSurfaces =
          List(
            UiSurface(
              modalId,
              SurfaceContent.ModalWorkflow(
                Modal.ReplaceWorkflow(ReplaceWorkflowState(statusMessage = Some("Nothing to replace")))
              ),
              SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
            )
          )
        )
      ),
      viewport
    )

    first.nodes.filter(_.role == AccessibilityRole.Status).map(_.id) should contain(s"surface:${runnerId.value}/status")
    modalSnapshot.nodes.filter(_.role == AccessibilityRole.Status).map(_.id) should contain(
      s"surface:${modalId.value}/status"
    )
    repeated.announcements shouldBe Nil
    changed.announcements.map(_.message) shouldBe List("Unknown command")
  }

  /** Coverage for issue #1611: the always-visible tab strip (`AppState.tabBarSurface`) was exposed as no accessibility
    * node at all -- the strip is painted entirely outside the `UiSceneSnapshot`/`SceneNode` pipeline `nodeFor` and
    * `surfaceControls` otherwise walk (`OverlayViewModel.fromState`'s `tabBar` is built straight from
    * `state.tabBarSurface`, never added to any of `workspace`/`floating`/`modal`), so a screen reader had no way to
    * discover the open tabs, which one was active, or how many there were.
    */
  private def bufferState(bufferIds: List[Int]): AppState =
    val initialState = AppState.initial(ChromeOn.config)
    val buffers      = bufferIds.map(id => BufferId(id) -> Buffer.fromString(BufferId(id), s"content-$id")).toMap
    initialState.copy(
      persisted = initialState.persisted.copy(
        buffers = buffers,
        bufferOrder = bufferIds.map(BufferId.apply),
        layout = initialState.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), BufferId(bufferIds.head)))
        )
      ),
      runtime = initialState.runtime.copy(viewportSize = Some(ViewportSize(60, 20)))
    )

  "AccessibilitySnapshot" should "expose no tab-bar nodes when at most one buffer is open" in {
    AccessibilitySnapshot
      .from(AppState.initial(ChromeOn.config), viewport)
      .nodes
      .map(_.id) should not contain "surface:tab-bar"
  }

  it should "expose one Button-role node per open tab, with only the active tab selected" in {
    val state    = bufferState(List(0, 1, 2))
    val snapshot = AccessibilitySnapshot.from(state, viewport)
    val tabs     = snapshot.nodes.filter(_.id.startsWith("surface:tab-bar/tab:"))

    tabs.map(_.id) shouldBe List("surface:tab-bar/tab:0", "surface:tab-bar/tab:1", "surface:tab-bar/tab:2")
    tabs.map(_.role) shouldBe List.fill(3)(AccessibilityRole.Button)
    tabs.map(_.name) shouldBe List("Buffer 0", "Buffer 1", "Buffer 2")
    tabs.map(_.selected) shouldBe List(true, false, false)
  }

  it should "move the selected tab node when the active tab changes" in {
    val state    = EditorState.switchToBuffer(bufferState(List(0, 1, 2)), BufferId(1))
    val snapshot = AccessibilitySnapshot.from(state, viewport)
    val tabs     = snapshot.nodes.filter(_.id.startsWith("surface:tab-bar/tab:"))

    tabs.map(_.selected) shouldBe List(false, true, false)
  }

  it should "expose the tab bar's close and new-tab affordances as their own actionable nodes" in {
    val state    = bufferState(List(0, 1, 2))
    val snapshot = AccessibilitySnapshot.from(state, viewport)
    val closes   = snapshot.nodes.filter(_.id.startsWith("surface:tab-bar/close:"))
    val newTab   = snapshot.nodes.find(_.id == "surface:tab-bar/new-tab")

    closes.map(_.id) shouldBe List("surface:tab-bar/close:0", "surface:tab-bar/close:1", "surface:tab-bar/close:2")
    closes.map(_.role) shouldBe List.fill(3)(AccessibilityRole.Button)
    closes.map(_.name) shouldBe List("Close Buffer 0", "Close Buffer 1", "Close Buffer 2")
    newTab.map(_.role) shouldBe Some(AccessibilityRole.Button)
    newTab.map(_.name) shouldBe Some("New tab")
  }

  it should "expose the tab bar's own node with a count and the active tab's title as its value" in {
    val state    = bufferState(List(0, 1, 2))
    val snapshot = AccessibilitySnapshot.from(state, viewport)
    val tabBar   = snapshot.nodes.find(_.id == "surface:tab-bar")

    tabBar.map(_.role) shouldBe Some(AccessibilityRole.Panel)
    tabBar.map(_.name) shouldBe Some("Tab bar")
    tabBar.flatMap(_.value).map(_.text) shouldBe Some("Buffer 0 (1 of 3)")
  }
