package com.serenity.state.manager

import cats.effect.IO
import com.serenity.config.CommentDisplayMode
import com.serenity.document.CommentRendering
import com.serenity.keystroke.events.*
import com.serenity.state.models.{*, given}
import com.serenity.state.reducers.{HiddenMarkerCaret, ReducerResult, Transition}
import com.serenity.ui.layout.WrappedLineCache

/** State the event pipeline exposes for applying a resolved editor click/press/drag target to buffer selection, as a
  * capability record rather than a trait -- nothing here breaks a construction-order cycle (#1389), so mockability is
  * the only reason this needs an interface at all, and a record fakes trivially without one (#1017).
  */
final private[manager] case class MouseHitTestingPort(
    currentState: IO[AppState],
    applyReducerResult: (ReducerResult, AppState) => IO[Unit],
    authoritativeScene: AuthoritativeUiScene,
    wrapCache: WrappedLineCache,
    // The in-app menu bar's menus, as the model has them now (undo and redo need more than the app state).
    menuBarMenus: IO[MenuBarMouseHitTesting.MenuFor] = IO.pure((_, _) => None)
)

/** Routes primary/secondary mouse click, press, drag, and move events to the editor, the context menu, the contextual
  * toolbar, the command palette, pinned panels, and the startup page, in the same precedence order the pipeline
  * dispatched them in before this extraction. Falls through to resolving an editor click/press/drag target (via
  * [[EditorMouseTargeting]]) only once every overlay above the editor has declined the event.
  */
final private[manager] class MouseHitTesting(
    port: MouseHitTestingPort,
    editorTargeting: EditorMouseTargeting,
    contextMenu: EditorContextMenuHitTesting,
    contextualToolbar: ContextualToolbarHitTesting,
    commandRunner: CommandRunnerMouseHitTesting,
    pinnedPanel: PinnedPanelMouseHitTesting,
    startupPage: StartupPageMouseHitTesting,
    commentLens: CommentLensMouseHitTesting,
    tabBarDrag: TabBarDragHitTesting,
    scrollbar: ScrollbarHitTesting
)(using balance: com.serenity.rope.Balance):

  private def commit[A](transition: Transition[A]): IO[A] =
    MouseTransition.commit(port.currentState, port.applyReducerResult)(transition)

  def handleMouseClick(click: MouseClick, state: AppState): IO[Unit] =
    click.button match
      case MouseButton.Secondary =>
        if MouseHitTestGeometry.isInsideFloatingSurface(click, state, port.authoritativeScene) then IO.unit
        else contextMenu.openEditorContextMenu(click, state)
      case MouseButton.Primary if scrollbarClaims(click, state) => IO.unit
      case MouseButton.Primary =>
        startupPage.handleStartupPageMouseClick(click, state).flatMap {
          case true => IO.unit
          // The menu bar before the open menu, whose click outside would close it rather than switch to another title.
          case false =>
            port.menuBarMenus.flatMap(menus => commit(MenuBarMouseHitTesting.click(click, state, menus))).flatMap {
              case true => IO.unit
              case false =>
                contextMenu.handleContextMenuMouseClick(click, state).flatMap {
                  case true => IO.unit
                  case false =>
                    contextualToolbar.handleContextualToolbarMouseClick(click, state).flatMap {
                      case true => IO.unit
                      case false =>
                        commandRunner.handleCommandRunnerMouseClick(click, state).flatMap {
                          case true => IO.unit
                          case false =>
                            commentLens.handleCommentLensMouseClick(click, state).flatMap {
                              case true => IO.unit
                              case false =>
                                commit(TabBarMouseHitTesting.click(click, state)).flatMap {
                                  case true => IO.unit
                                  case false =>
                                    commit(NoticeMouseHitTesting.click(click, state, port.authoritativeScene)).flatMap {
                                      case true  => IO.unit
                                      case false => clickBelowOverlays(click, state)
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
      case _ =>
        IO.unit

  /** Places the caret where a middle click pasting the primary selection landed (#3143), as a primary click would, and
    * says whether it did: a click on an overlay, a floating surface, a scrollbar or anything but a buffer's text pastes
    * nothing, so the text never lands under something the pointer was on.
    */
  def placeForPrimaryPaste(paste: PrimaryPaste, state: AppState): IO[Boolean] =
    val click = paste.click.copy(button = MouseButton.Primary, clickCount = 1, shiftDown = false)
    if scrollbar.claimsClick(click, state) ||
        MouseHitTestGeometry.isInsideFloatingSurface(click, state, port.authoritativeScene) ||
        TabBarMouseHitTesting.pointerTargetAt(state, click.col, click.row).nonEmpty
    then IO.pure(false)
    else
      editorTargeting.resolveMouseTarget(click, state).flatMap {
        case None => IO.pure(false)
        case target @ Some(_) =>
          val press = MousePress(click.col, click.row, click.pixelX, click.pixelY)
          commit(
            MouseHitTesting
              .editorPress(press, target)
              .flatMap(_ => MouseHitTesting.editorClick(click, target, port.wrapCache))
          ).as(true)
      }

  private def clickBelowOverlays(click: MouseClick, state: AppState): IO[Unit] =
    if MouseHitTestGeometry.isInsideFloatingSurface(click, state, port.authoritativeScene) then IO.unit
    else
      pinnedPanel.handlePinnedPanelMouseClick(click, state).flatMap {
        case true => IO.unit
        case false =>
          pinnedPanel.handlePinnedPanelLocationClick(click, state).flatMap {
            case true => IO.unit
            case false =>
              editorTargeting
                .resolveMouseTarget(click, state)
                .flatMap(target => commit(MouseHitTesting.editorClick(click, target, port.wrapCache)))
          }
      }

  private def scrollbarClaims(click: MouseClick, state: AppState): Boolean =
    scrollbar.claimsClick(click, state) &&
      !MouseHitTestGeometry.isInsideFloatingSurface(click, state, port.authoritativeScene)

  private def beginGesture(gesture: PointerGesture): IO[Unit] =
    commit(MouseHitTesting.recordGesture(gesture))

  /** A primary press something else took (the fallback header, a blocking modal) still ends the gesture before it, so
    * the drags after it carry nothing on (#3173).
    */
  def pressTakenElsewhere(press: MousePress): IO[Unit] =
    IO.whenA(press.button == MouseButton.Primary)(beginGesture(PointerGesture.Other))

  def handleMousePress(press: MousePress, state: AppState): IO[Unit] =
    if press.button != MouseButton.Primary then IO.unit
    else
      contextualToolbar.handleContextualToolbarMouseHover(press, state).flatMap {
        case true => beginGesture(PointerGesture.Other)
        case false =>
          commandRunner.handleCommandRunnerMouseHover(press, state).flatMap {
            case true => beginGesture(PointerGesture.Other)
            case false =>
              if MouseHitTestGeometry.isInsideFloatingSurface(press, state, port.authoritativeScene) then
                beginGesture(PointerGesture.Other)
              else
                scrollbar.handleScrollbarPress(press, state).flatMap {
                  case true => beginGesture(PointerGesture.ScrollbarDrag)
                  case false =>
                    tabBarDrag.handleTabBarPress(press, state).flatMap {
                      case true => beginGesture(PointerGesture.TabReorder)
                      case false =>
                        pinnedPanel.resizeHandleAt(press, state) match
                          case Some(_: PointerHitTarget.DockEdge) => beginGesture(PointerGesture.PanelResize)
                          case Some(_)                            => beginGesture(PointerGesture.TextAreaResize)
                          case None =>
                            pinnedPanel.handlePinnedPanelMouseSelect(press, state, focusPanel = true).flatMap {
                              case true => beginGesture(PointerGesture.Other)
                              case false =>
                                editorTargeting
                                  .resolveMouseTarget(press, state)
                                  .flatMap { target =>
                                    val gesture =
                                      if target.isDefined then PointerGesture.TextSelection else PointerGesture.Other
                                    commit(
                                      MouseHitTesting
                                        .editorPress(press, target)
                                        .flatMap(_ => MouseHitTesting.recordGesture(gesture))
                                    )
                                  }
                            }
                    }
                }
          }
      }

  /** A drag continues the gesture its press began. Without a recorded press it falls back to resolving the drag from
    * where the pointer is.
    */
  def handleMouseDrag(drag: MouseDrag, state: AppState): IO[Unit] =
    if drag.button != MouseButton.Primary then IO.unit
    else
      state.runtime.pointerGesture.activeGesture match
        case Some(PointerGesture.PanelResize)    => pinnedPanel.handlePinnedPanelResizeDrag(drag, state).void
        case Some(PointerGesture.TextAreaResize) => pinnedPanel.handleTextAreaResizeDrag(drag, state).void
        case Some(PointerGesture.TabReorder)     => tabBarDrag.handleTabBarDrag(drag, state).void
        case Some(PointerGesture.ScrollbarDrag)  => scrollbar.handleScrollbarDrag(drag, state).void
        case Some(PointerGesture.TextSelection)  => editorDrag(drag, state)
        case Some(PointerGesture.Other)          => IO.unit
        case None                                => dragFromPointer(drag, state)

  private def dragFromPointer(drag: MouseDrag, state: AppState): IO[Unit] =
    pinnedPanel.handleTextAreaResizeDrag(drag, state).flatMap {
      case true => IO.unit
      case false =>
        pinnedPanel.handlePinnedPanelResizeDrag(drag, state).flatMap {
          case true => IO.unit
          case false =>
            tabBarDrag.handleTabBarDrag(drag, state).flatMap {
              case true  => IO.unit
              case false => editorDrag(drag, state)
            }
        }
    }

  private def editorDrag(drag: MouseDrag, state: AppState): IO[Unit] =
    if MouseHitTestGeometry.isInsideFloatingSurface(drag, state, port.authoritativeScene) then IO.unit
    else
      editorTargeting
        .resolveMouseTarget(drag, state)
        .flatMap(target => commit(MouseHitTesting.editorDrag(target)))

  def handleMouseMove(move: MouseMove, state: AppState): IO[Unit] =
    hoverTarget(move, state).flatMap(target =>
      commit(MouseHitTesting.recordPointerShape(PointerShape.forTarget(target)))
    )

  private def hoverTarget(move: MouseMove, state: AppState): IO[PointerHitTarget] =
    def clearHover(target: PointerHitTarget, tab: Option[BufferId] = None): IO[PointerHitTarget] =
      commit(EditorMouseTargeting.hover(None)).flatMap(_ => commit(MouseHitTesting.recordHoveredTab(tab))).as(target)
    commit(MenuBarMouseHitTesting.hover(move.col, move.row, state)).flatMap {
      case true => clearHover(PointerHitTarget.Control)
      case false =>
        contextMenu.handleContextMenuMouseHover(move, state).flatMap {
          case true => clearHover(PointerHitTarget.Control)
          case false =>
            contextualToolbar.handleContextualToolbarMouseHover(move, state).flatMap {
              case true => clearHover(PointerHitTarget.Control)
              case false =>
                commandRunner.handleCommandRunnerMouseHover(move, state).flatMap {
                  case true => clearHover(PointerHitTarget.Control)
                  case false =>
                    if MouseHitTestGeometry.isInsideFloatingSurface(move, state, port.authoritativeScene) then
                      clearHover(PointerHitTarget.Inert)
                    else
                      TabBarMouseHitTesting
                        .pointerTargetAt(state, move.col, move.row)
                        .orElse(
                          pinnedPanel.resizeHandleAt(move, state)
                        ) match
                        case Some(target) =>
                          clearHover(target, TabBarMouseHitTesting.hoveredTabAt(state, move.col, move.row))
                        case None =>
                          pinnedPanel.handlePinnedPanelMouseHover(move, state).flatMap {
                            case true => clearHover(PointerHitTarget.Control)
                            case false =>
                              editorTargeting
                                .resolveMouseTarget(move, state)
                                .flatMap(target =>
                                  commit(EditorMouseTargeting.hover(target))
                                    .as(target.fold(PointerHitTarget.Inert)(_ => PointerHitTarget.EditorText))
                                )
                          }
                }
            }
        }
    }

private[manager] object MouseHitTesting:

  /** Beginning any gesture but a scrollbar drag lets go of a thumb an earlier press took hold of. */
  def recordGesture(gesture: PointerGesture): Transition[Unit] =
    Transition.modify(state =>
      val pointer = state.runtime.pointerGesture
      val grab    = pointer.scrollbarGrab.filter(_ => gesture == PointerGesture.ScrollbarDrag)
      if pointer.activeGesture.contains(gesture) && pointer.scrollbarGrab == grab then state
      else
        state.copy(runtime =
          state.runtime.copy(pointerGesture = pointer.copy(activeGesture = Some(gesture), scrollbarGrab = grab))
        )
    )

  /** The tab under the pointer, which a frontend with a hover shows the close box of. Leaves `state` untouched when it
    * is already the hovered one, so only a pointer that crosses from one tab to another changes anything.
    */
  def recordHoveredTab(tab: Option[BufferId]): Transition[Unit] =
    Transition.modify(state =>
      val gesture = state.runtime.pointerGesture
      if gesture.hoveredTab == tab then state
      else state.copy(runtime = state.runtime.copy(pointerGesture = gesture.copy(hoveredTab = tab)))
    )

  def recordPointerShape(shape: PointerShape, underModal: Boolean = false): Transition[Unit] =
    Transition.modify(state =>
      val gesture = state.runtime.pointerGesture
      if gesture.pointerShape == shape && gesture.shapeUnderModal == underModal then state
      else
        state.copy(runtime =
          state.runtime.copy(pointerGesture = gesture.copy(pointerShape = shape, shapeUnderModal = underModal))
        )
    )

  /** A click on an editor target moves the cursor there (a double/triple click selects the word/line, a shift-click
    * extends the selection) and dismisses any open context menu; a click on no editor target only dismisses the menu.
    */
  def editorClick(
    click: MouseClick,
    target: Option[(PaneId, Buffer, CursorPosition)],
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
  ): Transition[Unit] =
    target.fold(EditorContextMenuHitTesting.dismissIfOpen) { (paneId, buffer, clickedCursor) =>
      Transition.modify(state =>
        val pressed = state.runtime.pointerGesture.clickedEditorTarget
          .flatMap(_.pressedAt)
          .exists(pointerOf(click).isClickOf)
        val landed = landedOn(state, goesOn = pressed || click.clickCount > 1, paneId, buffer.id, clickedCursor)
        val clicked =
          recordLanding(
            applyEditorClick(state, click, paneId, buffer.id, landed),
            ClickedEditorTarget(paneId, buffer.id, landed, click.clickCount)
          )
        typewriterCentred(clicked, buffer.id, wrapCache)
      )
    }

  /** Where in the text a press or click lands: one that `goesOn` from the last (the click of a press, or a later one of
    * a series) lands where that did, as long as that text is still there. The text can have moved under a pointer that
    * stayed still (#3297).
    */
  private def landedOn(
    state: AppState,
    goesOn: Boolean,
    paneId: PaneId,
    bufferId: BufferId,
    underPointer: CursorPosition
  ): CursorPosition =
    state.runtime.pointerGesture.clickedEditorTarget
      .filter(first => goesOn && first.paneId == paneId && first.bufferId == bufferId)
      .map(_.cursor)
      .filter(cursor =>
        state.persisted.buffers
          .get(bufferId)
          .flatMap(_.document.content.getLine(cursor.line))
          .exists(_.length >= cursor.column)
      )
      .getOrElse(underPointer)

  private def recordLanding(state: AppState, landed: ClickedEditorTarget): AppState =
    state.copy(runtime =
      state.runtime.copy(pointerGesture = state.runtime.pointerGesture.copy(clickedEditorTarget = Some(landed)))
    )

  private def pointerOf(event: MouseInputEvent): PointerPosition =
    PointerPosition(event.col, event.row, event.pixelX.zip(event.pixelY))

  /** A press that has become a drag has no click to come. */
  private def withoutPress(state: AppState): AppState =
    state.runtime.pointerGesture.clickedEditorTarget
      .filter(_.pressedAt.nonEmpty)
      .fold(state)(target => recordLanding(state, target.copy(pressedAt = None)))

  /** Typewriter scrolling brings a clicked line to the pane's middle (#2570). Only the click does: a press or a drag
    * moving the view would slide the text out from under the pointer mid-selection.
    */
  private def typewriterCentred(state: AppState, bufferId: BufferId, wrapCache: WrappedLineCache): AppState =
    if state.persisted.config.surfaceConfig.typewriterScrollingEnabled then
      CursorViewport.placed(state, bufferId, wrapCache)
    else state

  /** A press moves the cursor (a shift-press extends the selection), so a following drag selects from there. The second
    * and third of a series select the word and the line already: no click follows if the pointer moves before the
    * release, and a hand moves it a little (#3297).
    */
  def editorPress(press: MousePress, target: Option[(PaneId, Buffer, CursorPosition)]): Transition[Unit] =
    target.fold(Transition.unit) { (paneId, buffer, pressedCursor) =>
      Transition.modify { state =>
        state.persisted.buffers.get(buffer.id).fold(state) { current =>
          val landed = landedOn(state, goesOn = press.clickCount > 1, paneId, buffer.id, pressedCursor)
          val selection =
            if press.shiftDown then EditorMouseTargeting.rangeSelectionFromAnchor(current, landed)
            else unitSelectionAt(state, current, landed, press.clickCount)
          recordLanding(
            placeCursor(state, paneId, current, selection.map(_.focus).getOrElse(landed), selection.map(_.anchor)),
            ClickedEditorTarget(paneId, buffer.id, landed, press.clickCount, Some(pointerOf(press)))
          )
        }
      }
    }

  /** A drag extends the selection from wherever the preceding press left the cursor to the dragged-over position, by
    * whole words from a double click and whole lines from a triple click.
    */
  def editorDrag(target: Option[(PaneId, Buffer, CursorPosition)]): Transition[Unit] =
    target.fold(Transition.unit) { (paneId, buffer, draggedCursor) =>
      Transition.modify { state =>
        state.persisted.buffers.get(buffer.id).fold(state) { current =>
          val selection = draggedByUnits(state, paneId, current, draggedCursor).getOrElse {
            val anchor =
              current.primarySelection
                .map(_.anchor)
                .orElse(Some(current.editing.cursors.head.position))
                .getOrElse(draggedCursor)
            Selection(anchor, draggedCursor)
          }
          val anchor = Option.when(selection.anchor != selection.focus)(selection.anchor)
          placeCursor(withoutPress(state), paneId, current, selection.focus, anchor)
        }
      }
    }

  /** The word a double click at `cursor` selects, or the line a triple click does. */
  private def unitSelectionAt(
    state: AppState,
    buffer: Buffer,
    cursor: CursorPosition,
    clickCount: Int
  ): Option[Selection] =
    if clickCount >= 3 then EditorMouseTargeting.lineSelectionAtCursor(buffer, cursor)
    else if clickCount == 2 then
      EditorMouseTargeting.wordSelectionAtCursor(
        buffer,
        cursor,
        EditingContext.wordStyle(state, buffer),
        HiddenMarkerCaret.hiddenColumnsOn(state, buffer, cursor.line)
      )
    else None

  /** The selection of a drag that began on a double or triple click: the word or line it began on, and every one from
    * there to the pointer. `None` for any other drag.
    */
  private def draggedByUnits(
    state: AppState,
    paneId: PaneId,
    buffer: Buffer,
    dragged: CursorPosition
  ): Option[Selection] =
    for
      pressed <- state.runtime.pointerGesture.clickedEditorTarget
      if pressed.paneId == paneId && pressed.bufferId == buffer.id
      from <- unitSelectionAt(state, buffer, pressed.cursor, pressed.clickCount)
    yield
      val to    = unitSelectionAt(state, buffer, dragged, pressed.clickCount).getOrElse(Selection(dragged, dragged))
      val order = summon[Ordering[CursorPosition]]
      if order.lt(to.start, from.start) then Selection(from.end, to.start)
      else Selection(from.start, order.max(from.end, to.end))

  /** Applies a resolved editor click's cursor/selection to its buffer, dismisses any open context menu, and -- in
    * floating display mode, for a plain click inside a highlighted comment range -- layers the read-only floating lens
    * on top (#1222).
    */
  private def applyEditorClick(
    s: AppState,
    click: MouseClick,
    paneId: PaneId,
    bufferId: BufferId,
    clickedCursor: CursorPosition
  ): AppState =
    s.persisted.buffers.get(bufferId) match
      case None => EditorContextMenuHitTesting.dismissContextMenu(s)
      case Some(current) =>
        val selection =
          if click.shiftDown then EditorMouseTargeting.rangeSelectionFromAnchor(current, clickedCursor)
          else unitSelectionAt(s, current, clickedCursor, click.clickCount)
        val focusCursor = selection.map(_.focus).getOrElse(clickedCursor)
        val withCursor = EditorContextMenuHitTesting.dismissContextMenu(
          placeCursor(s, paneId, current, focusCursor, selection.map(_.anchor))
        )
        if opensFloatingCommentLens(click, s, current, clickedCursor) then
          CommentRendering.openLensAtCursor(withCursor, CommentLensMode.ReadOnly)
        else withCursor

  private def placeCursor(
    state: AppState,
    paneId: PaneId,
    buffer: Buffer,
    focusCursor: CursorPosition,
    anchor: Option[CursorPosition]
  ): AppState =
    state.copy(persisted =
      state.persisted.copy(
        buffers = state.persisted.buffers.updated(
          buffer.id,
          buffer.copy(editing = EditingState.fromCursors(List(Cursor(focusCursor, anchor))))
        ),
        focus = Focus.EditorPane(paneId),
        layout = state.persisted.layout.copy(activeEditorPaneId = Some(paneId))
      )
    )

  /** A plain (unmodified, single) click landing inside a highlighted `DocumentComment` range opens the read-only
    * floating lens in floating display mode (#1222) -- a double/triple click or shift-click is a word/line/range
    * selection gesture instead, and margin display mode already shows every comment persistently, so neither opens the
    * floating lens here.
    */
  private def opensFloatingCommentLens(
    click: MouseClick,
    state: AppState,
    buffer: Buffer,
    clickedCursor: CursorPosition
  ): Boolean =
    click.clickCount <= 1 && !click.shiftDown &&
      state.persisted.config.surfaceConfig.commentDisplayMode == CommentDisplayMode.Floating &&
      buffer.annotations.shownComments(state.runtime.resolvedCommentsVisible).exists(_.contains(clickedCursor))
