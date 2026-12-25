package com.serenity.ui.layout

import com.serenity.state.models.{AppState, CursorPosition, Focus, PaneId}

/** Where a frame painted its text (#2971): the scene it was painted from, and the focused pane's primary cursor. Built
  * from what the frame already holds and asked only on demand, so publishing one with every frame costs no layout, and
  * an accessibility thread can query it while the next frame is painted.
  */
final case class FrameGeometry(
    scene: UiSceneSnapshot,
    cellMetrics: CellMetrics,
    measuresText: Boolean,
    focusedCaret: Option[(PaneId, CursorPosition)]
):

  /** Where the focused pane's primary caret is painted: what the input method's candidate window hangs off. */
  def caret: Option[PixelRect] =
    focusedCaret.flatMap((paneId, position) =>
      TextGeometry.caretRect(scene, paneId, position, cellMetrics, measuresText)
    )

  def caretAt(paneId: PaneId, position: CursorPosition): Option[PixelRect] =
    TextGeometry.caretRect(scene, paneId, position, cellMetrics, measuresText)

  /** One rect per painted row of the text from `from` up to `to`; nothing for text scrolled out of sight. */
  def textRects(paneId: PaneId, from: CursorPosition, to: CursorPosition): List[PixelRect] =
    TextGeometry.rangeRects(scene, paneId, from, to, cellMetrics, measuresText)

  /** The caret position nearest a canvas pixel in pane `paneId`. */
  def positionAt(paneId: PaneId, pixelX: Int, pixelY: Int): Option[CursorPosition] =
    TextGeometry.positionAt(scene, paneId, pixelX, pixelY, cellMetrics, measuresText)

object FrameGeometry:

  def of(state: AppState, scene: UiSceneSnapshot, cellMetrics: CellMetrics, measuresText: Boolean): FrameGeometry =
    FrameGeometry(scene, cellMetrics, measuresText, focusedCaret(state))

  /** The focused pane and its primary caret, or `None` while the keyboard is outside the document. */
  def focusedCaret(state: AppState): Option[(PaneId, CursorPosition)] =
    state.persisted.focus match
      case Focus.EditorPane(paneId) =>
        state.persisted.layout.editorPanes
          .get(paneId)
          .flatMap(_.bufferId)
          .flatMap(state.persisted.buffers.get)
          .map(buffer => paneId -> buffer.editing.cursors.head.position)
      case _ => None
