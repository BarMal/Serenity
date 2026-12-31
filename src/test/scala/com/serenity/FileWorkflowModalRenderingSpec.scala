package com.serenity

import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FileWorkflowModalRenderingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  "RendererEntryPoints.render" should "paint file workflow fields, suggestions, and confirmation footer through the shared modal surface" in {
    val workflow = FileWorkflowState(
      mode = FileWorkflowMode.SaveAs,
      filename = "notes.scala",
      path = "/tmp/project/new/nested",
      activeField = FileWorkflowField.Path,
      suggestions = List(
        FileWorkflowSuggestion("/tmp/project", isDirectory = true),
        FileWorkflowSuggestion("/tmp/project/new", isDirectory = true)
      ),
      selectedSuggestionIndex = 1,
      missingPathSegments = List("new", "nested"),
      confirmCreateDirectories = true
    )
    val buffer = Buffer
      .fromString(bufferId, "alpha\nbeta\ngamma")
      .copy(
        editing = EditingState(List(CursorPosition(1, 2)))
      )
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("file-modal")),
        theme = Theme.light
      ),
      runtime = AppState.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("file-modal"),
            SurfaceContent.ModalWorkflow(Modal.FileWorkflow(workflow)),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val surface = new MockRenderSurface(100, 30)
    val layout  = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))
    val overlay = layout.belowCursorOverlayRect.getOrElse(fail("Expected below-cursor overlay rect"))
    val paneRect = LayoutEngine
      .calculatePaneLayouts(state, layout)
      .getOrElse(paneId, fail("Expected pane layout"))
    val contentRect = CursorLayout.contentRectForPane(paneRect)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      ViewportSize(100, 30),
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val filenameLine =
      (overlay.x + 1 until overlay.right - 1).map(x => surface.getChar(x, overlay.y + 2)).mkString.trim
    val pathLine =
      (overlay.x + 1 until overlay.right - 1).map(x => surface.getChar(x, overlay.y + 3)).mkString.trim
    val innerLines =
      (overlay.y + 1 until overlay.bottom - 1).toList.map { y =>
        (overlay.x + 1 until overlay.right - 1).map(x => surface.getChar(x, y)).mkString.trim
      }

    filenameLine should include("Filename")
    filenameLine should include("notes.scala")
    pathLine should include("Path")
    val pathTexts = surface.styledPutStringCalls.filter(_.y == overlay.y + 3).map(_.s)
    pathTexts should contain allOf ("tmp/", "project/")
    innerLines.exists(_.contains("/tmp/project/new/")) shouldBe true
    innerLines.exists(_.contains("Create directories: new / nested")) shouldBe true
    // Centered, fixed-width like the command palette (issue #1253) -- no longer spans the full editor-pane width.
    overlay.width shouldBe math.min(contentRect.width, 72)
    overlay.x shouldBe (contentRect.x + math.max(0, (contentRect.width - overlay.width) / 2))

    val suggestionRowsHighlighted =
      List(overlay.y + 5, overlay.y + 6).exists { y =>
        surface.getBg(overlay.x + 1, y) == state.persisted.theme.highlighted.background
      }
    suggestionRowsHighlighted shouldBe true

    // Save As renders Format as a selectable input row (no colon), matching the Filename/Path pattern above it --
    // Open (below) keeps the plain "Format:" label since it has no format concept.
    val formatLine = (overlay.x + 1 until overlay.right - 1).map(x => surface.getChar(x, overlay.y + 4)).mkString.trim
    formatLine should include("Format")
    formatLine should include("Scala")
  }

  it should "keep the tail of a long workspace path on screen, not the OS temp-dir boilerplate at its head" in {
    // Built explicitly rather than a real filesystem temp path, so this is deterministic regardless of the actual
    // OS's temp-directory convention -- the bug this guards was a macOS-only CI failure caused by `/var/folders/.../T/`
    // being far longer than Linux's `/tmp/` (`TuiFileWorkflowSpec`, "should prefill the form with the current file
    // and its own workspace").
    val macLikePrefix = "/var/folders/36/tjdph2t965j8snz9_vkdnw0r0000gn/T/"
    val sessionDir    = "tui-session1234567890123456789"
    val workflow = FileWorkflowState(
      mode = FileWorkflowMode.SaveAs,
      filename = "notes.md",
      path = macLikePrefix + sessionDir,
      activeField = FileWorkflowField.Path
    )
    val buffer = Buffer
      .fromString(bufferId, "alpha\nbeta\ngamma")
      .copy(
        editing = EditingState(List(CursorPosition(1, 2)))
      )
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("file-modal")),
        theme = Theme.light
      ),
      runtime = AppState.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("file-modal"),
            SurfaceContent.ModalWorkflow(Modal.FileWorkflow(workflow)),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val surface = new MockRenderSurface(200, 56)
    val layout  = LayoutEngine.calculateLayout(state, ViewportSize(200, 56))
    val overlay = layout.belowCursorOverlayRect.getOrElse(fail("Expected below-cursor overlay rect"))

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      ViewportSize(200, 56),
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val pathLine =
      (overlay.x + 1 until overlay.right - 1).map(x => surface.getChar(x, overlay.y + 3)).mkString.trim

    pathLine should include(sessionDir)
    pathLine should not include "folders"
  }

  it should "paint file workflow status messages when a target cannot be opened" in {
    val workflow = FileWorkflowState(
      mode = FileWorkflowMode.Open,
      filename = "missing.scala",
      path = "/tmp/project",
      statusMessage = Some("File not found: /tmp/project/missing.scala")
    )
    val buffer = Buffer
      .fromString(bufferId, "alpha\nbeta\ngamma")
      .copy(
        editing = EditingState(List(CursorPosition(1, 2)))
      )
    val pane = EditorPane.withBuffer(paneId, bufferId)
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.Surface(SurfaceId("file-modal")),
        theme = Theme.light
      ),
      runtime = AppState.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("file-modal"),
            SurfaceContent.ModalWorkflow(Modal.FileWorkflow(workflow)),
            SurfacePresentation.Floating(Some(CursorPosition(1, 2)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )
    val surface = new MockRenderSurface(100, 30)
    val layout  = LayoutEngine.calculateLayout(state, ViewportSize(100, 30))
    val overlay = layout.belowCursorOverlayRect.getOrElse(fail("Expected below-cursor overlay rect"))
    val paneRect = LayoutEngine
      .calculatePaneLayouts(state, layout)
      .getOrElse(paneId, fail("Expected pane layout"))
    val contentRect = CursorLayout.contentRectForPane(paneRect)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      ViewportSize(100, 30),
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val innerLines =
      (overlay.y + 1 until overlay.bottom - 1).toList.map { y =>
        (overlay.x + 1 until overlay.right - 1).map(x => surface.getChar(x, y)).mkString.trim
      }

    innerLines.mkString(" ") should include("File not found:")
    innerLines.mkString(" ") should include("missing.scala")
    // Centered, fixed-width like the command palette (issue #1253) -- no longer spans the full editor-pane width.
    overlay.width shouldBe math.min(contentRect.width, 72)
    overlay.x shouldBe (contentRect.x + math.max(0, (contentRect.width - overlay.width) / 2))
  }

  it should "dim the workspace behind a blocking modal" in {
    val close = ModalDialog(
      SurfaceId("close-confirmation"),
      Modal.Confirm(ConfirmPrompt.closeUnsaved("notes.scala")),
      ModalPlacement.Centered
    )
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(focus = Focus.Modal),
      runtime = AppState.initial.runtime.copy(modalStack = List(close))
    )
    val surface = new MockRenderSurface(100, 30)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      ViewportSize(100, 30),
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.alphaCalls should contain(0.4f)
    surface.currentAlphaValue shouldBe 1.0f
  }

  it should "paint the open dialog as a modal over the startup page" in {
    val startPage = StartupPage(
      title = "Welcome to Serenity",
      options = List("New document", "Open file", "Open folder"),
      selectedIndex = 1
    )
    val workflow = FileWorkflowState(
      mode = FileWorkflowMode.Open,
      path = "/home/user",
      activeField = FileWorkflowField.Path
    )
    val startupId = SurfaceId("surface-0")
    val modalId   = SurfaceId("surface-1")
    val state = AppState.empty.copy(
      persisted = AppState.empty.persisted.copy(
        focus = Focus.Modal,
        theme = Theme.light
      ),
      runtime = AppState.empty.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            startupId,
            SurfaceContent.StartPage(startPage),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        ),
        modalStack = List(ModalDialog(modalId, Modal.FileWorkflow(workflow), ModalPlacement.Centered))
      )
    )
    val viewportSize = ViewportSize(100, 30)
    val surface      = new MockRenderSurface(100, 30)
    val layout       = LayoutEngine.calculateLayout(state, viewportSize)
    val modalDialog  = state.runtime.modalStack.find(_.id == modalId).getOrElse(fail("Expected modal dialog"))
    val modalRect    = LayoutEngine.calculateModalRect(modalDialog, state, layout)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewportSize,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val innerLines =
      (modalRect.y + 1 until modalRect.bottom - 1).toList.map { y =>
        (modalRect.x + 1 until modalRect.right - 1).map(x => surface.getChar(x, y)).mkString.trim
      }
    innerLines.exists(_.contains("Path")) shouldBe true
  }
