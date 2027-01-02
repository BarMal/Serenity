package com.serenity.state.manager

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.command.CommandRegistry
import com.serenity.command.menu.{EditorMenu, MenuTitle}
import com.serenity.config.HotkeyOverrides
import com.serenity.keystroke.events.*
import com.serenity.state.components.ContextMenuChoice
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, Transition}
import com.serenity.ui.layout.*

/** State the event pipeline exposes for opening, hovering, and selecting from the editor's right-click context menu.
  * `resolveMouseTarget` stays owned by the pipeline's core mouse-targeting module since it is shared with click/press/
  * drag handling, not exclusive to the context menu. As a capability record rather than a trait -- nothing here breaks
  * a construction-order cycle (#1389), so mockability is the only reason this needs an interface at all, and a record
  * fakes trivially without one (#1017).
  */
final private[manager] case class EditorContextMenuHitTestingPort(
    reductions: ReductionCommit,
    resolveMouseTarget: (MouseInputEvent, AppState) => IO[Option[(PaneId, Buffer, CursorPosition)]],
    spellingItems: (AppState, Buffer, CursorPosition) => IO[List[ContextMenuItem]] = (_, _, _) => IO.pure(Nil)
)

/** Opens the editor context menu at a resolved click target, and hit-tests hover/click against its open items,
  * independent of every other mouse target.
  */
final private[manager] class EditorContextMenuHitTesting(port: EditorContextMenuHitTestingPort):
  import port.*

  private def commit[A](transition: Transition[A]): IO[A] =
    MouseTransition.commit(reductions)(transition)

  def openEditorContextMenu(click: MouseClick, state: AppState): IO[Unit] =
    resolveMouseTarget(click, state).flatMap { target =>
      target
        .traverse((_, buffer, clicked) => spellingItems(state, buffer, clicked))
        .flatMap(spelling =>
          commit(
            EditorContextMenuHitTesting
              .open(target, spelling.getOrElse(Nil), Some(ScreenPosition(click.col, click.row)))
          )
        )
    }

  def handleContextMenuMouseHover(event: MouseInputEvent, state: AppState): IO[Boolean] =
    commit(EditorContextMenuHitTesting.hover(event, state))

  def handleContextMenuMouseClick(click: MouseClick, state: AppState): IO[Boolean] =
    commit(EditorContextMenuHitTesting.click(click, state))

private[manager] object EditorContextMenuHitTesting:

  private val ContextMenuSurfaceId = ContextMenuChain.RootId

  /** Opens the menu on a resolved editor target, with its corner at `pointer` or else below the target; a secondary
    * click on no editor target only dismisses a menu that is already open.
    */
  def open(
    target: Option[(PaneId, Buffer, CursorPosition)],
    spelling: List[ContextMenuItem] = Nil,
    pointer: Option[ScreenPosition] = None
  ): Transition[Unit] =
    target match
      case Some((paneId, buffer, clicked)) =>
        Transition.modify { state =>
          editorContextMenu(Focus.EditorPane(paneId), EditorMenu.Site(state, buffer, clicked), spelling).fold(state) {
            menu => pointer.fold(withMenu(state, menu, clicked))(withMenuAtPointer(state, menu, _))
          }
        }
      case None =>
        dismissIfOpen

  /** `state` with `menu` open just below `at`, replacing any menu already open. */
  def withMenu(state: AppState, menu: ContextMenu, at: CursorPosition): AppState =
    shown(state, menu, SurfacePresentation.Floating(Some(at), SurfacePlacement.BelowCursor))

  /** `state` with `menu` open with its corner at `pointer`, replacing any menu already open. */
  def withMenuAtPointer(state: AppState, menu: ContextMenu, pointer: ScreenPosition): AppState =
    shown(state, menu, SurfacePresentation.Floating(None, SurfacePlacement.AtPointer(pointer.x, pointer.y)))

  private def shown(state: AppState, menu: ContextMenu, presentation: SurfacePresentation): AppState =
    val surface = UiSurface(ContextMenuSurfaceId, SurfaceContent.ContextMenu(menu), presentation)
    state
      .copy(runtime =
        state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(isContextMenuSurface) :+ surface)
      )
      .pushFocus(Focus.Surface(ContextMenuSurfaceId))

  def hover(event: MouseInputEvent, state: AppState): Transition[Boolean] =
    contextMenuSelectionAt(event, state) match
      case Some((_, _, index, depth)) =>
        Transition.modify(ContextMenuChain.pointedAt(_, depth, index)).as(true)
      case None =>
        Transition.pure(false)

  def click(click: MouseClick, state: AppState): Transition[Boolean] =
    scrolledBy(click, state).fold(clickOnItem(click, state))(Transition.modify(_).as(true))

  /** What scrolls the menu, where `click` is on a row that says there is more. */
  private def scrolledBy(click: MouseClick, state: AppState): Option[AppState => AppState] =
    contextMenuHitAt(click, state).flatMap { (_, menu, hit, depth) =>
      ContextMenuSurfaceComposition.scrollsTo(hit).map { next =>
        val step = if next < menu.centre then -1 else 1
        ContextMenuChain.scrolledTo(_, depth, ContextMenuChoice.nearestEnabled(menu, next, step))
      }
    }

  private def clickOnItem(click: MouseClick, state: AppState): Transition[Boolean] =
    contextMenuSelectionAt(click, state) match
      case Some((_, menu, index, depth)) =>
        menu.items.lift(index) match
          case Some(item) if opensSubmenu(item) =>
            Transition.modify(ContextMenuChain.pointedAt(_, depth, index)).as(true)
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
    * composition `OverlayViewModel` paints from, via `SurfaceHitRegion.hitAt`, rather than a parallel row calculation.
    * Mirrors `ModalMouseHitTesting.modalHitAt`.
    */
  private def opensSubmenu(item: ContextMenuItem): Boolean =
    item.action match
      case ContextMenuAction.Open(_) => true
      case _                         => false

  /** The row under the pointer, in the innermost open menu that has the pointer, with that menu's depth in the chain.
    */
  private def contextMenuSelectionAt(
    event: MouseInputEvent,
    state: AppState
  ): Option[(UiSurface, ContextMenu, Int, Int)] =
    for
      (surface, menu, hit, depth) <- contextMenuHitAt(event, state)
      absoluteIndex               <- hit.focusId.value.stripPrefix("context-menu-item-").toIntOption
    yield (surface, menu, absoluteIndex, depth)

  private def contextMenuHitAt(
    event: MouseInputEvent,
    state: AppState
  ): Option[(UiSurface, ContextMenu, SurfaceHitRegion, Int)] =
    state.runtime.viewportSize.flatMap { viewportSize =>
      val scene = UiSceneSnapshot.from(state, viewportSize)
      ContextMenuChain
        .of(state)
        .zipWithIndex
        .reverseIterator
        .flatMap {
          case ((surface, menu), depth) =>
            for
              node <- scene.nodesInPaintOrder.find(_.id == SceneNodeId.Surface(surface.id))
              _    <- Option.when(node.frameRect.contains(event.col, event.row))(())
              (x, y) = MouseHitTestGeometry.sceneCell(event, state)
              hit <- ContextMenuSurfaceComposition.forState(menu, node.frameRect, state).hitAt(x, y)
            yield (surface, menu, hit, depth)
        }
        .nextOption()
    }

  /** True for a click inside the menu's content rect that lands on no painted row at all -- neither an item nor the
    * title/footer chrome rows -- so it should be swallowed rather than falling through to the editor underneath.
    * Checked against every `paintBoxes` rect (not just `hitRegions`) because the title and footer rows are painted but
    * intentionally not selectable, and a click on them is not a "gap" either.
    */
  private def isContextMenuItemGap(event: MouseInputEvent, state: AppState): Boolean =
    state.runtime.viewportSize.exists { viewportSize =>
      val scene = UiSceneSnapshot.from(state, viewportSize)
      ContextMenuChain.of(state).exists { (surface, menu) =>
        scene.nodesInPaintOrder.find(_.id == SceneNodeId.Surface(surface.id)).exists { node =>
          val composition = ContextMenuSurfaceComposition.forState(menu, node.frameRect, state)
          val (x, y)      = MouseHitTestGeometry.sceneCell(event, state)
          composition.bounds.contains(x, y) &&
          !composition.paintBoxes.exists(_.rect.contains(x, y))
        }
      }
    }

  private def editorContextMenu(
    targetFocus: Focus,
    site: EditorMenu.Site,
    spelling: List[ContextMenuItem]
  ): Option[ContextMenu] =
    val contents = site.app.persisted.config.surfaceConfig.contextMenuContents
    val editing = MenuBarCatalog.contextItems(
      EditorMenu.items(site, contents, CommandRegistry.withToggleUI, HotkeyOverrides.runningOs)
    )
    val offered = if spelling.isEmpty then editing else spelling ++ startingGroup(editing)
    Option.when(offered.nonEmpty) {
      val menu = ContextMenu(MenuTitle.Editor.text, targetFocus, offered, clicked = Some(site.clicked))
      menu.withSelectedIndex(ContextMenuChoice.nearestEnabled(menu, 0, 1))
    }

  private def startingGroup(items: List[ContextMenuItem]): List[ContextMenuItem] =
    items.zipWithIndex.map((item, index) => if index == 0 then item.copy(startsGroup = true) else item)

  private def isContextMenuSurface(surface: UiSurface): Boolean =
    surface.content match
      case SurfaceContent.ContextMenu(_) => true
      case _                             => false
