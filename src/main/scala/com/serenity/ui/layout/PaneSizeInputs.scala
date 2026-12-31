package com.serenity.ui.layout

import com.serenity.state.models.*

/** What the size of every editor pane is worked out from, so that a commit can tell that no pane has changed size. Less
  * than what [[ChromeLayoutMemo]] compares: focus and floating surfaces change the window's layout but never a pane's
  * size, and a jump or a key with a popup open changes them every time.
  *
  * It runs on every key, so a part of the state that is the same object is not looked into: a typed key replaces only
  * its buffer.
  */
private[serenity] object PaneSizeInputs:

  /** Whether nothing that decides a pane's size differs, for a window of `viewportSize`. The config is compared by
    * identity alone: comparing every setting costs more than sizing the panes again for the odd config rebuilt the
    * same.
    */
  def same(a: AppState, b: AppState, viewportSize: ViewportSize): Boolean =
    (a.persisted.config eq b.persisted.config) && (a.runtime.capabilities eq b.runtime.capabilities) &&
      sameArrangement(a, b) && sameChrome(a, b, viewportSize) && sameDocuments(a, b)

  private def sameArrangement(a: AppState, b: AppState): Boolean =
    val (before, after) = (a.persisted.layout, b.persisted.layout)
    ((before eq after) || (before.workspaceTree == after.workspaceTree && shownBuffers(a) == shownBuffers(b))) &&
    before.maximizedWorkspaceNodeId == after.maximizedWorkspaceNodeId &&
    (after.maximizedWorkspaceNodeId.isEmpty || expandedPanel(a) == expandedPanel(b))

  private def shownBuffers(state: AppState): Map[PaneId, Option[BufferId]] =
    state.persisted.layout.editorPanes.view.mapValues(_.bufferId).toMap

  private def expandedPanel(state: AppState): Option[SurfaceId] = state.expandedPanelSurface.map(_.id)

  private def sameChrome(a: AppState, b: AppState, viewportSize: ViewportSize): Boolean =
    val untouched =
      (a.runtime.uiSurfaces eq b.runtime.uiSurfaces) && (a.runtime.summons eq b.runtime.summons) &&
        (a.runtime.menuBar eq b.runtime.menuBar) && (a.runtime.titleBar eq b.runtime.titleBar) &&
        a.persisted.focus == b.persisted.focus &&
        a.persisted.bufferOrder.size == b.persisted.bufferOrder.size
    untouched || (a.chrome == b.chrome && ChromeFrame.of(a, viewportSize) == ChromeFrame.of(b, viewportSize))

  private def sameDocuments(a: AppState, b: AppState): Boolean =
    (a.persisted.buffers eq b.persisted.buffers) ||
      (PaneTextArea.counterWidths(a) == PaneTextArea.counterWidths(b) &&
        b.persisted.layout.editorPanes.values.flatMap(_.bufferId).forall(id => showsProse(a, id) == showsProse(b, id)))

  /** Prose alone is set in the prose column. */
  private def showsProse(state: AppState, id: BufferId): Boolean =
    state.persisted.buffers.get(id).exists(EditingContext.bufferKind(_).isProse)
