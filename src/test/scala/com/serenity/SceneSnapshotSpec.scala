package com.serenity

import com.serenity.command.{CommandRegistry, CommandRunner}
import com.serenity.config.AppConfig
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SceneSnapshotSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(100, 32)

  "UiSceneSnapshot" should "describe editor panes, pinned panels, and floating surfaces in paint order" in {
    val paneId  = PaneId(0)
    val panelId = SurfaceId("outline")
    val floating = UiSurface(
      SurfaceId("quick-info"),
      SurfaceContent.QuickInfo("map"),
      SurfacePresentation.Floating(Some(CursorPosition(0, 0)), SurfacePlacement.AboveCursor)
    )
    val docked =
      DockedPanelFixtures.dock(AppState.initial, panelId, SurfaceContent.Outline(Nil), PanelPosition.Left, 20)
    val state = docked.copy(runtime = docked.runtime.copy(uiSurfaces = docked.runtime.uiSurfaces :+ floating))

    val scene = UiSceneSnapshot.from(state, viewport)

    scene.workspace.map(_.id) should contain(SceneNodeId.EditorPane(paneId))
    scene.workspace.map(_.id) should contain(SceneNodeId.EditorPaneHeader(paneId))
    scene.workspace.map(_.id) should contain(SceneNodeId.Surface(panelId))
    scene.floating.map(_.id) shouldBe List(SceneNodeId.Surface(floating.id))
    scene.nodesInPaintOrder.map(_.layer) shouldBe List(
      SceneLayer.Workspace,
      SceneLayer.Workspace,
      SceneLayer.Workspace,
      SceneLayer.Floating
    )
    scene.nodesInPaintOrder.foreach { node =>
      node.hitRegions.foreach(region => node.frameRect.containsRect(region.rect) shouldBe true)
    }
  }

  it should "paint a maximised docked surface after editor content without changing the workspace tree" in {
    val panel = UiSurface(
      SurfaceId("outline"),
      SurfaceContent.Outline(Nil),
      SurfacePresentation.Docked
    )
    val tree = AppState.initial.persisted.layout.workspaceTree
      .flatMap(
        _.dock(panel.id, PanelPosition.Right, WorkspaceNodeId("split"), WorkspaceNodeId("dock-outline"))
      )
      .getOrElse(fail("expected docked workspace"))
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        layout = AppState.initial.persisted.layout.copy(
          workspaceTree = Some(tree),
          maximizedWorkspaceNodeId = tree.nodeIdForSurface(panel.id)
        ),
        focus = Focus.Surface(panel.id)
      ),
      runtime = AppState.initial.runtime.copy(uiSurfaces = List(panel))
    )

    val scene = UiSceneSnapshot.from(state, viewport)

    scene.workspace.last.id shouldBe SceneNodeId.Surface(panel.id)
    scene.workspace.last.frameRect shouldBe scene.calculatedLayout.editorPanelRect
    state.persisted.layout.workspaceTree shouldBe Some(tree)
  }

  it should "give a maximised docked surface the whole workspace, line numbers' space included" in {
    val panelId = SurfaceId("outline")
    val docked =
      DockedPanelFixtures.dock(ChromeOn.initial, panelId, SurfaceContent.Outline(Nil), PanelPosition.Left, 20)
    val layout = docked.persisted.layout
    val state = docked.copy(persisted =
      docked.persisted.copy(layout =
        layout.copy(maximizedWorkspaceNodeId = layout.workspaceTree.flatMap(_.nodeIdForSurface(panelId)))
      )
    )

    val scene = UiSceneSnapshot.from(state, viewport)

    scene.workspace.find(_.id == SceneNodeId.Surface(panelId)).map(_.frameRect) shouldBe
      Some(scene.calculatedLayout.editorPanelRect)
  }

  it should "own the editor contract and visible text snapshots consumed by clients" in {
    val state  = AppState.initial
    val scene  = UiSceneSnapshot.from(state, viewport)
    val paneId = state.persisted.layout.activeEditorPaneId.getOrElse(fail("expected active pane"))
    val buffer = state.persisted.layout
      .editorPanes(paneId)
      .bufferId
      .flatMap(state.persisted.buffers.get)
      .getOrElse(fail("expected buffer"))
    val snapshot = TextLayoutSnapshot.fromBuffer(
      buffer,
      panelWidthPx = 640,
      TestFontSpecs.logical("Monospaced", 12f),
      wrapCache = TestMeasure.wrapCache()
    )

    scene.editorContract.paneLayout(paneId) shouldBe scene.paneLayouts.get(paneId)
    scene.withTextSnapshots(Map(paneId -> snapshot)).textSnapshot(paneId) shouldBe Some(snapshot)
  }

  it should "own the rendered active-pane header as a contained workspace node" in {
    val paneId = PaneId(0)
    val scene  = UiSceneSnapshot.from(AppState.initial, viewport)
    val pane = scene.workspace
      .find(_.id == SceneNodeId.EditorPane(paneId))
      .getOrElse(fail("expected editor pane"))
    val header = scene.workspace
      .find(_.id == SceneNodeId.EditorPaneHeader(paneId))
      .getOrElse(fail("expected active-pane header"))

    header.layer shouldBe SceneLayer.Workspace
    header.frameRect shouldBe scene.paneLayouts(paneId).headerRect
    header.frameRect.width should be >= pane.frameRect.width
    header.hitRegions.map(_.kind) should contain(SceneHitKind.Header)
    header.hitRegions.foreach(region => header.frameRect.containsRect(region.rect) shouldBe true)
    scene.focusOrder should not contain header.id
  }

  it should "characterize stacked floating surfaces in scene paint order" in {
    val cursor = CursorPosition(1, 2)
    val bufferBase = Buffer
      .fromString(BufferId(1), "alpha\nbeta\ngamma\ndelta")
    val buffer = bufferBase.copy(editing = EditingState(List(cursor)))
    val first = UiSurface(
      SurfaceId("contextual-toolbar"),
      SurfaceContent.ContextualToolbar(ContextualToolbarState()),
      SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
    )
    val second = UiSurface(
      SurfaceId("command-runner"),
      SurfaceContent.CommandPalette(CommandRunner.empty.activate(CommandRegistry.default, AppConfig.default)),
      SurfacePresentation.Floating(Some(cursor), SurfacePlacement.BelowCursor)
    )
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = AppState.initial.persisted.layout.copy(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), PaneId(0))))
        )
      ),
      runtime = AppState.initial.runtime.copy(uiSurfaces = List(first, second))
    )

    val scene          = UiSceneSnapshot.from(state, viewport)
    val expectedFrames = scene.calculatedLayout.belowCursorOverlayStack

    scene.floating.map(_.id) shouldBe expectedFrames.map((surfaceId, _) => SceneNodeId.Surface(surfaceId))
    scene.floating.zip(expectedFrames).foreach {
      case (node, (_, frame)) =>
        val surfaceId = node.id match
          case SceneNodeId.Surface(id) => id
          case _                       => fail("expected floating surface node")
        node.frameRect shouldBe frame
        node.contentRect shouldBe SurfaceFrameLayout
          .forContent(
            frame,
            state.surfaceById(surfaceId).getOrElse(fail("expected surface")).content
          )
          .contentRect
        node.hitRegions.foreach(region => node.frameRect.containsRect(region.rect) shouldBe true)
    }
  }

  it should "retain the current floating presentation for modal workflows" in {
    val modal = UiSurface(
      SurfaceId("find"),
      SurfaceContent.ModalWorkflow(Modal.Find(TextField.of("needle"), Vector.empty, 0)),
      SurfacePresentation.Floating(Some(CursorPosition(0, 0)), SurfacePlacement.BelowCursor)
    )

    val scene = UiSceneSnapshot.from(
      AppState.initial.copy(runtime = AppState.initial.runtime.copy(uiSurfaces = List(modal))),
      viewport
    )

    scene.modalBackdrop shouldBe None
    scene.modal shouldBe Nil
    scene.floating.map(_.id) shouldBe List(SceneNodeId.Surface(modal.id))
  }

  it should "place blocking close workflows above the workspace with a backdrop" in {
    val close = ModalDialog(
      SurfaceId("close-confirmation"),
      Modal.Confirm(ConfirmPrompt.closeUnsaved("notes.scala")),
      ModalPlacement.Centered
    )
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(focus = Focus.Modal),
      runtime = AppState.initial.runtime.copy(modalStack = List(close))
    )

    val scene = UiSceneSnapshot.from(state, viewport)

    scene.floating shouldBe Nil
    scene.modalBackdrop.map(_.layer) shouldBe Some(SceneLayer.ModalBackdrop)
    scene.modal.map(_.id) shouldBe List(SceneNodeId.Surface(close.id))
    scene.nodesInPaintOrder.takeRight(2).map(_.layer) shouldBe List(SceneLayer.ModalBackdrop, SceneLayer.Modal)
    scene.focusOrder.headOption shouldBe Some(SceneNodeId.Surface(close.id))
  }

  it should "restrict focus traversal to the top modal" in {
    val floating = UiSurface(
      SurfaceId("quick-info"),
      SurfaceContent.QuickInfo("map"),
      SurfacePresentation.Floating(Some(CursorPosition(0, 0)), SurfacePlacement.AboveCursor)
    )
    val close = ModalDialog(
      SurfaceId("close-confirmation"),
      Modal.Confirm(ConfirmPrompt.closeUnsaved("notes.scala")),
      ModalPlacement.Centered
    )
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(focus = Focus.Modal),
      runtime = AppState.initial.runtime.copy(uiSurfaces = List(floating), modalStack = List(close))
    )

    val scene = UiSceneSnapshot.from(state, viewport)

    scene.focusOrder shouldBe List(SceneNodeId.Surface(close.id))
  }

  it should "keep a modal workflow floating until its presentation makes it modal" in {
    val close = UiSurface(
      SurfaceId("close-confirmation"),
      SurfaceContent.ModalWorkflow(
        Modal.Confirm(ConfirmPrompt.closeUnsaved("notes.scala"))
      ),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )

    val scene = UiSceneSnapshot.from(
      AppState.initial.copy(runtime = AppState.initial.runtime.copy(uiSurfaces = List(close))),
      viewport
    )

    scene.modal shouldBe Nil
    scene.modalBackdrop shouldBe None
    scene.floating.map(_.id) shouldBe List(SceneNodeId.Surface(close.id))
  }

  it should "characterize multi-pane geometry and place the focused pane first in focus order" in {
    val firstPane  = PaneId(0)
    val secondPane = PaneId(1)
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        layout = Layout(
          editorPanes = Map(
            firstPane  -> EditorPane.empty(firstPane),
            secondPane -> EditorPane.empty(secondPane)
          ),
          activeEditorPaneId = Some(secondPane),
          workspaceTree = Some(
            WorkspaceTree(
              WorkspaceNode.Split(
                WorkspaceNodeId("editors"),
                SplitAxis.Horizontal,
                0.5,
                WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${firstPane.value}"), firstPane),
                WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${secondPane.value}"), secondPane)
              )
            )
          )
        ),
        focus = Focus.EditorPane(secondPane)
      )
    )

    val scene = UiSceneSnapshot.from(state, viewport)

    scene.workspace.map(_.id) should contain allOf (
      SceneNodeId.EditorPane(firstPane),
      SceneNodeId.EditorPane(secondPane)
    )
    scene.focusOrder.headOption shouldBe Some(SceneNodeId.EditorPane(secondPane))
    scene.workspace.foreach { node =>
      node.hitRegions.foreach(region => node.frameRect.containsRect(region.rect) shouldBe true)
    }
  }

  it should "characterize an expanded surface as a workspace node and focus target" in {
    val surfaceId = SurfaceId("diagnostics")
    val docked =
      DockedPanelFixtures.dock(AppState.initial, surfaceId, SurfaceContent.Diagnostics(Nil), PanelPosition.Right, 22)
    val expandedState = DockedPanelFixtures.expand(docked, surfaceId)
    val state         = expandedState.copy(persisted = expandedState.persisted.copy(focus = Focus.Surface(surfaceId)))

    val scene = UiSceneSnapshot.from(state, viewport)
    val expanded =
      scene.workspace.find(_.id == SceneNodeId.Surface(surfaceId)).getOrElse(fail("expected expanded surface"))

    scene.calculatedLayout.expandedPanelRect shouldBe Some(expanded.frameRect)
    scene.focusOrder.headOption shouldBe Some(SceneNodeId.Surface(surfaceId))
  }

  it should "expose the calculated layout as a temporary compatibility adapter" in {
    val state = AppState.initial

    val scene = UiSceneSnapshot.from(state, viewport)

    scene.calculatedLayout shouldBe LayoutEngine.calculateLayoutWithUI(state, viewport)
    scene.paneLayouts shouldBe LayoutEngine.calculateEditorPaneLayouts(state, scene.calculatedLayout)
  }
end SceneSnapshotSpec
