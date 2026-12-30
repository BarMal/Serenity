package com.serenity.state.manager

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.command.{CommandRegistry, scope}
import com.serenity.config.AppConfigOps.*
import com.serenity.keystroke.events.*
import com.serenity.state.components.ContextMenuChoice
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, ReducerResult, Transition}
import com.serenity.ui.layout.*

/** State the event pipeline exposes for opening, hovering, and selecting from the editor's right-click context menu.
  * `resolveMouseTarget` stays owned by the pipeline's core mouse-targeting module since it is shared with click/press/
  * drag handling, not exclusive to the context menu. As a capability record rather than a trait -- nothing here breaks
  * a construction-order cycle (#1389), so mockability is the only reason this needs an interface at all, and a record
  * fakes trivially without one (#1017).
  */
final private[manager] case class EditorContextMenuHitTestingPort(
    currentState: IO[AppState],
    applyReducerResult: (ReducerResult, AppState) => IO[Unit],
    resolveMouseTarget: (MouseInputEvent, AppState) => IO[Option[(PaneId, Buffer, CursorPosition)]],
    spellingItems: (AppState, Buffer, CursorPosition) => IO[List[ContextMenuItem]] = (_, _, _) => IO.pure(Nil)
)

/** Opens the editor context menu at a resolved click target, and hit-tests hover/click against its open items,
  * independent of every other mouse target.
  */
final private[manager] class EditorContextMenuHitTesting(port: EditorContextMenuHitTestingPort):
  import port.*

  private def commit[A](transition: Transition[A]): IO[A] =
    MouseTransition.commit(currentState, applyReducerResult)(transition)

  def openEditorContextMenu(click: MouseClick, state: AppState): IO[Unit] =
    resolveMouseTarget(click, state).flatMap { target =>
      target
        .traverse((_, buffer, clicked) => spellingItems(state, buffer, clicked))
        .flatMap(spelling => commit(EditorContextMenuHitTesting.open(target, spelling.getOrElse(Nil))))
    }

  def handleContextMenuMouseHover(event: MouseInputEvent, state: AppState): IO[Boolean] =
    commit(EditorContextMenuHitTesting.hover(event, state))

  def handleContextMenuMouseClick(click: MouseClick, state: AppState): IO[Boolean] =
    commit(EditorContextMenuHitTesting.click(click, state))

private[manager] object EditorContextMenuHitTesting:

  private val ContextMenuSurfaceId = SurfaceId("context-menu")

  private val EditorContextMenuGroups: List[List[String]] =
    List(
      List("copy", "cut", "paste", "select-all"),
      List("save", "save-as"),
      List("find", "replace"),
      List("bold", "italic", "underline"),
      List("heading-1", "heading-2", "heading-3", "paragraph-body"),
      List("align-left", "align-center", "align-right", "align-justify"),
      List("goto-line", "toggle-bookmark", "next-bookmark", "previous-bookmark"),
      List("add-document-comment", "delete-document-comment", "next-document-comment", "previous-document-comment"),
      List("navigate-back", "navigate-forward", "next-document-symbol", "previous-document-symbol"),
      List("markdown-preview", "toggle-outline-panel")
    )

  /** Opens the menu below a resolved editor target; a secondary click on no editor target only dismisses a menu that is
    * already open.
    */
  def open(
    target: Option[(PaneId, Buffer, CursorPosition)],
    spelling: List[ContextMenuItem] = Nil
  ): Transition[Unit] =
    target match
      case Some((paneId, _, clickedCursor)) =>
        Transition
          .inspect(_.editingContext)
          .flatMap(editing => openMenu(paneId, clickedCursor, editing, spelling))
      case None =>
        dismissIfOpen

  private def openMenu(
    paneId: PaneId,
    clickedCursor: CursorPosition,
    editing: EditingContext,
    spelling: List[ContextMenuItem]
  ): Transition[Unit] =
    editorContextMenu(Focus.EditorPane(paneId), editing, spelling).fold(Transition.unit) { menu =>
      Transition.modify(withMenu(_, menu, clickedCursor))
    }

  /** `state` with `menu` open just below `at`, replacing any menu already open. */
  def withMenu(state: AppState, menu: ContextMenu, at: CursorPosition): AppState =
    val surface = UiSurface(
      id = ContextMenuSurfaceId,
      content = SurfaceContent.ContextMenu(menu),
      presentation = SurfacePresentation.Floating(Some(at), SurfacePlacement.BelowCursor)
    )
    state
      .copy(runtime =
        state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(isContextMenuSurface) :+ surface)
      )
      .pushFocus(Focus.Surface(ContextMenuSurfaceId))

  def hover(event: MouseInputEvent, state: AppState): Transition[Boolean] =
    contextMenuSelectionAt(event, state) match
      // A disabled item takes no highlight; the pointer over it is still the menu's.
      case Some((_, menu, index)) if !menu.items.lift(index).exists(_.enabled) => Transition.pure(true)
      case Some((surface, menu, index)) =>
        Transition
          .modify { current =>
            current.copy(runtime =
              current.runtime.copy(uiSurfaces =
                current.runtime.uiSurfaces.replacedWhere(_.id == surface.id)(
                  _.copy(content = SurfaceContent.ContextMenu(menu.withSelectedIndex(index)))
                )
              )
            )
          }
          .as(true)
      case None =>
        Transition.pure(false)

  def click(click: MouseClick, state: AppState): Transition[Boolean] =
    contextMenuSelectionAt(click, state) match
      case Some((_, menu, index)) =>
        menu.items.lift(index) match
          case Some(item) if item.enabled =>
            Transition.modify(ContextMenuChoice.closedOn(menu, item)) *>
              ContextMenuChoice
                .command(item)
                .traverse_(command => Transition.emit(AppEffect.ExecuteCommand(command)))
                .as(true)
          case Some(_) => Transition.pure(true)
          case None    => Transition.pure(false)
      case None if isContextMenuItemGap(click, state) =>
        Transition.pure(true)
      case None if state.contextMenuSurface.isDefined =>
        Transition.modify(dismissContextMenu).as(true)
      case None =>
        Transition.pure(false)

  val dismissIfOpen: Transition[Unit] =
    Transition.modify(state => if state.contextMenuSurface.isDefined then dismissContextMenu(state) else state)

  def dismissContextMenu(state: AppState): AppState = state.withoutContextMenu

  /** Resolves hover/click against the context menu's own `ResolvedSurfaceComposition` (issue #819, slice 2) -- the same
    * composition `OverlayViewModel` paints from, via `SurfaceHitRegion.hitAt`, rather than a parallel
    * `MouseHitTestGeometry.overlayItemIndex` row calculation. Mirrors `ModalMouseHitTesting.modalHitAt`.
    */
  private def contextMenuSelectionAt(
    event: MouseInputEvent,
    state: AppState
  ): Option[(UiSurface, ContextMenu, Int)] =
    for
      (surface, menu, hit) <- contextMenuHitAt(event, state)
      absoluteIndex        <- hit.focusId.value.stripPrefix("context-menu-item-").toIntOption
    yield (surface, menu, absoluteIndex)

  private def contextMenuHitAt(
    event: MouseInputEvent,
    state: AppState
  ): Option[(UiSurface, ContextMenu, SurfaceHitRegion)] =
    for
      viewportSize <- state.runtime.viewportSize
      surface      <- state.contextMenuSurface
      menu <- surface.content match
        case SurfaceContent.ContextMenu(menu) => Some(menu)
        case _                                => None
      node <- UiSceneSnapshot
        .from(state, viewportSize)
        .nodesInPaintOrder
        .find(_.id == SceneNodeId.Surface(surface.id))
      _ <- Option.when(node.frameRect.contains(event.col, event.row))(())
      hit <- ContextMenuSurfaceComposition
        .forMenu(
          menu,
          node.frameRect,
          state.persisted.config.effectiveCommandRunnerItemGapRows,
          SurfaceFrameLayout.itemTargetRowsFor(surface.content, state.persisted.config.interfaceDensity)
        )
        .hitAt(event.col.toDouble, event.row.toDouble)
    yield (surface, menu, hit)

  /** True for a click inside the menu's content rect that lands on no painted row at all -- neither an item nor the
    * title/footer chrome rows -- so it should be swallowed rather than falling through to the editor underneath.
    * Checked against every `paintBoxes` rect (not just `hitRegions`) because the title and footer rows are painted but
    * intentionally not selectable, and a click on them is not a "gap" either.
    */
  private def isContextMenuItemGap(event: MouseInputEvent, state: AppState): Boolean =
    (for
      viewportSize <- state.runtime.viewportSize
      surface      <- state.contextMenuSurface
      menu <- surface.content match
        case SurfaceContent.ContextMenu(menu) => Some(menu)
        case _                                => None
      node <- UiSceneSnapshot
        .from(state, viewportSize)
        .nodesInPaintOrder
        .find(_.id == SceneNodeId.Surface(surface.id))
      contentRect = SurfaceFrameLayout(node.frameRect).contentRect
      composition = ContextMenuSurfaceComposition.forMenu(
        menu,
        node.frameRect,
        state.persisted.config.effectiveCommandRunnerItemGapRows,
        SurfaceFrameLayout.itemTargetRowsFor(surface.content, state.persisted.config.interfaceDensity)
      )
    yield contentRect.contains(event.col, event.row) &&
      !composition.paintBoxes.exists(_.rect.contains(event.col.toDouble, event.row.toDouble)))
      .getOrElse(false)

  private def editorContextMenu(
    targetFocus: Focus,
    editing: EditingContext,
    spelling: List[ContextMenuItem]
  ): Option[ContextMenu] =
    val registry = CommandRegistry.withToggleUI
    val groups = EditorContextMenuGroups.map(_.flatMap { name =>
      registry
        .findCommand(name)
        .filter(_.scope.admits(editing))
        .map(command => ContextMenuItem.running(command.name, command.label, command))
    })
    val offered = (spelling :: groups).filter(_.nonEmpty) match
      case first :: later => first ++ later.flatMap(startingGroup)
      case Nil            => Nil
    Option.when(offered.nonEmpty)(ContextMenu("editor", targetFocus, offered))

  private def startingGroup(items: List[ContextMenuItem]): List[ContextMenuItem] =
    items.zipWithIndex.map((item, index) => if index == 0 then item.copy(startsGroup = true) else item)

  private def isContextMenuSurface(surface: UiSurface): Boolean =
    surface.content match
      case SurfaceContent.ContextMenu(_) => true
      case _                             => false
