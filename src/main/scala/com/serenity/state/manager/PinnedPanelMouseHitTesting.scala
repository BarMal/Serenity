package com.serenity.state.manager

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.config.{AppConfig, ExplorerOpenMode}
import com.serenity.document.DocumentNavigation
import com.serenity.keystroke.events.*
import com.serenity.state.components.*
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, PanelFocusHistory, Transition}
import com.serenity.ui.layout.*
import com.serenity.ui.widget.ListScroll

/** State the event pipeline exposes for selecting, activating, navigating, and resizing pinned/expanded panels, as a
  * capability record rather than a trait -- nothing here breaks a construction-order cycle (#1389), so mockability is
  * the only reason this needs an interface at all, and a record fakes trivially without one (#1017).
  */
final private[manager] case class PinnedPanelMouseHitTestingPort(
    reductions: ReductionCommit,
    runComponent: (AppState => ComponentResult) => IO[Unit],
    updateConfig: (AppConfig => AppConfig) => IO[AppConfig],
    resizePinnedPanel: (PanelTarget, Int) => IO[Unit],
    authoritativeScene: AuthoritativeUiScene
)

/** Hit-tests mouse input against pinned/expanded panel rows (directory tree, outline, comments, diagnostics), navigates
  * the active editor to a selected location, and resizes panels and the text-area insets from a drag, independent of
  * every other mouse target.
  *
  * Row selection and navigation are pure transitions in the companion. Three steps stay IO here because no `AppEffect`
  * expresses them: activating a double-clicked directory row (a `ComponentResult` applied through the pipeline),
  * resizing a panel, and persisting a text-area inset change to the config.
  */
final private[manager] class PinnedPanelMouseHitTesting(port: PinnedPanelMouseHitTestingPort):
  import port.*

  private def commit(transition: Transition[Boolean]): IO[Boolean] =
    MouseTransition.commit(reductions)(transition)

  def handlePinnedPanelMouseClick(click: MouseClick, state: AppState): IO[Boolean] =
    if click.button != MouseButton.Primary then IO.pure(false)
    else
      commit(PinnedPanelMouseHitTesting.select(click, state, focusPanel = true, authoritativeScene)).flatTap {
        case true => activateSelectedDirectoryRow(click)
        case _    => IO.unit
      }

  /** Activation resolves against the committed selection, the same row a keyboard Enter would now activate. */
  private def activateSelectedDirectoryRow(click: MouseClick): IO[Unit] =
    runComponent(
      PinnedPanelMouseHitTesting.activation(click, _, authoritativeScene).getOrElse(ComponentResult.NoChange)
    )

  def handlePinnedPanelMouseSelect(
    event: MouseInputEvent,
    state: AppState,
    focusPanel: Boolean
  ): IO[Boolean] =
    commit(PinnedPanelMouseHitTesting.select(event, state, focusPanel, authoritativeScene))

  def handlePinnedPanelMouseHover(event: MouseInputEvent, state: AppState): IO[Boolean] =
    commit(PinnedPanelMouseHitTesting.hover(event, state, authoritativeScene))

  def handlePinnedPanelWheel(wheel: MouseWheel, state: AppState): IO[Boolean] =
    commit(PinnedPanelMouseHitTesting.wheel(wheel, state, authoritativeScene))

  def handleHelpWheel(wheel: MouseWheel, state: AppState): IO[Boolean] =
    commit(PinnedPanelMouseHitTesting.helpWheel(wheel, state, authoritativeScene))

  def handlePinnedPanelLocationClick(click: MouseClick, state: AppState): IO[Boolean] =
    commit(PinnedPanelMouseHitTesting.locationClick(click, state, authoritativeScene))

  def handlePinnedPanelResizeDrag(drag: MouseDrag, state: AppState): IO[Boolean] =
    PinnedPanelMouseHitTesting.panelResizeFromDrag(drag, state) match
      case Some(LayoutEngine.PinnedPanelDragResize(position, size)) =>
        resizePinnedPanel(PanelTarget.ByPosition(position), size).as(true)
      case None =>
        IO.pure(false)

  def resizeHandleAt(event: MouseInputEvent, state: AppState): Option[PointerHitTarget] =
    state.runtime.viewportSize.flatMap { viewportSize =>
      PinnedPanelMouseHitTesting.resizeHandleAt(event, authoritativeScene.forState(state, viewportSize))
    }

  def handleTextAreaResizeDrag(drag: MouseDrag, state: AppState): IO[Boolean] =
    PinnedPanelMouseHitTesting.textAreaInsetFromDrag(drag, state) match
      case Some(inset) => updateConfig(inset.applyTo).as(true)
      case None        => IO.pure(false)

private[manager] object PinnedPanelMouseHitTesting:

  /** `scroll` is pinned to the rows the panel was painted with, so selecting `row` leaves them where they are. */
  final private case class PinnedDirectoryMouseHit(
      surface: UiSurface,
      position: PanelPosition,
      tree: DirectoryTreeData,
      row: DirectoryTreeRow,
      scroll: ListScroll
  )

  /** A list panel row under the pointer: the location it stands for, and the panel's scroll pinned to the rows painted.
    */
  final private case class ListRowHit[A](surface: UiSurface, items: List[A], location: Location, scroll: ListScroll)

  enum TextAreaInsetDrag:
    case Left(value: Double)
    case Right(value: Double)
    case Top(value: Double)
    case Bottom(value: Double)

    def applyTo(config: AppConfig): AppConfig =
      this match
        case Left(value)   => config.withTextAreaLeftInset(value)
        case Right(value)  => config.withTextAreaRightInset(value)
        case Top(value)    => config.withTextAreaTopInset(value)
        case Bottom(value) => config.withTextAreaBottomInset(value)

    def side: PanelPosition =
      this match
        case Left(_)   => PanelPosition.Left
        case Right(_)  => PanelPosition.Right
        case Top(_)    => PanelPosition.Top
        case Bottom(_) => PanelPosition.Bottom

  def select(
    event: MouseInputEvent,
    state: AppState,
    focusPanel: Boolean,
    authoritativeScene: AuthoritativeUiScene
  ): Transition[Boolean] =
    pinnedDirectoryMouseHitAt(event, state, authoritativeScene) match
      case Some(hit) => Transition.modify(selectPinnedDirectoryRow(_, hit, focusPanel)).as(true)
      case None      => Transition.pure(false)

  /** Hovering highlights the row under the pointer without taking focus from the editor. */
  def hover(event: MouseInputEvent, state: AppState, authoritativeScene: AuthoritativeUiScene): Transition[Boolean] =
    pinnedDirectoryMouseHitAt(event, state, authoritativeScene)
      .map(hit => selectPinnedDirectoryRow(_, hit, focusPanel = false))
      .orElse(pinnedOutlineMouseHitAt(event, state, authoritativeScene).map { hit =>
        val scope = hit.surface.content match
          case outline: SurfaceContent.Outline => outline.scope
          case _                               => OutlineScope.Document
        replaceContent(_, hit.surface.id, SurfaceContent.Outline(hit.items, Some(hit.location), hit.scroll, scope))
      })
      .orElse(pinnedCommentsMouseHitAt(event, state, authoritativeScene).map { hit =>
        replaceContent(_, hit.surface.id, SurfaceContent.Comments(hit.items, Some(hit.location), hit.scroll))
      })
      .orElse(pinnedDiagnosticsMouseHitAt(event, state, authoritativeScene).map { hit =>
        replaceContent(_, hit.surface.id, SurfaceContent.Diagnostics(hit.items, Some(hit.location), hit.scroll))
      })
      .fold(Transition.pure(false))(highlight => Transition.modify(highlight).as(true))

  /** The wheel over a docked list panel scrolls that panel, whichever pane or panel has focus, and leaves its highlight
    * where it is. `false` when the pointer is over no such panel, so the wheel goes on to the focused component.
    */
  def wheel(event: MouseWheel, state: AppState, authoritativeScene: AuthoritativeUiScene): Transition[Boolean] =
    state.runtime.viewportSize
      .flatMap { viewportSize =>
        authoritativeScene
          .forState(state, viewportSize)
          .workspace
          .reverseIterator
          .collectFirst {
            case SceneNode(SceneNodeId.Surface(surfaceId), _, frameRect, _, _, _)
                if frameRect.contains(event.col, event.row) =>
              surfaceId -> frameRect
          }
      }
      .flatMap { (surfaceId, frameRect) =>
        state
          .surfaceById(surfaceId)
          .filter(panelPosition(_, state).nonEmpty)
          .flatMap(surface =>
            ListPanelScrolling.wheeled(surface.content, frameRect, event.lines, state.activeCursorPosition)
          )
          .map(scrolled => Transition.modify(replaceContent(_, surfaceId, scrolled)).as(true))
      }
      .getOrElse(Transition.pure(false))

  /** The wheel over the shortcuts help scrolls it, which leaves focus where it is. A surface floating over the help
    * takes the wheel instead.
    */
  def helpWheel(event: MouseWheel, state: AppState, authoritativeScene: AuthoritativeUiScene): Transition[Boolean] =
    val scrolled = for
      viewportSize <- state.runtime.viewportSize
      help <- state.visibleFloatingSurfaces
        .filter(MouseHitTestGeometry.insideFloatingSurface(event, state, viewportSize, _, authoritativeScene))
        .lastOption
        .filter(_.id == SurfaceId.ShortcutsHelp)
      frameRect <- authoritativeScene.forState(state, viewportSize).editorContract.overlayRect(help.id)
      content   <- ListPanelScrolling.wheeled(help.content, frameRect, event.lines, state.activeCursorPosition)
    yield Transition.modify(replaceContent(_, help.id, content)).as(true)
    scrolled.getOrElse(Transition.pure(false))

  /** What the `clickCount`th click of a run does to a row, if anything. A single-click mode acts on the first click
    * only, so the second click of a double-click does not undo what the first did (a folder toggled twice). In preview
    * mode the second click keeps a file's preview tab, and does nothing to a folder.
    */
  def clickEvent(mode: ExplorerOpenMode, clickCount: Int, isFolder: Boolean): Option[PanelInputEvent] =
    mode match
      case ExplorerOpenMode.DoubleClick => Option.when(clickCount >= 2)(PanelInputEvent.Activate)
      case ExplorerOpenMode.SingleClick => Option.when(clickCount == 1)(PanelInputEvent.Activate)
      case ExplorerOpenMode.Preview =>
        if clickCount == 1 then Some(PanelInputEvent.Preview)
        else Option.when(!isFolder)(PanelInputEvent.Activate)

  /** What a click on a directory row does once the click itself has selected that row, resolved against the state
    * carrying that selection, for the configured `explorer.open_mode`. `None` for a click that does not open the row or
    * no longer lands on one.
    */
  def activation(
    click: MouseClick,
    selectedState: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Option[ComponentResult] =
    val mode = selectedState.persisted.config.inputConfig.explorerOpenMode
    pinnedDirectoryMouseHitAt(click, selectedState, authoritativeScene).flatMap { hit =>
      clickEvent(mode, click.clickCount, hit.row.isDirectory).map(event =>
        PinnedPanelComponent(hit.position, wrapCache = authoritativeScene.wrappedLines)
          .processEvent(event, selectedState)
      )
    }

  def locationClick(
    click: MouseClick,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Transition[Boolean] =
    if click.button != MouseButton.Primary then Transition.pure(false)
    else
      pinnedCommentsMouseHitAt(click, state, authoritativeScene) match
        case Some(ListRowHit(_, _, location, _)) =>
          Transition
            .modify(PanelLocationNavigation.commentAt(_, location, wrapCache = authoritativeScene.wrappedLines))
            .as(true)
        case None =>
          pinnedLocationMouseHitAt(click, state, authoritativeScene) match
            case Some(location) =>
              PanelLocationNavigation.elsewhere(state, location) match
                case Some(command) => Transition.emit(AppEffect.ExecuteCommandUnrecorded(command)).as(true)
                case None =>
                  Transition
                    .modify(PanelLocationNavigation.editorAt(_, location, wrapCache = authoritativeScene.wrappedLines))
                    .as(true)
            case None => Transition.pure(false)

  /** The resize handle under `event`, resolved from the same regions a drag resizes from and in the same precedence
    * (text-area margin before dock), so the pointer shape promises exactly what a drag would do.
    */
  def resizeHandleAt(event: MouseInputEvent, scene: UiSceneSnapshot): Option[PointerHitTarget] =
    textAreaInsetAt(event, scene.editorContract)
      .map(inset => PointerHitTarget.TextAreaMargin(inset.side))
      .orElse(
        PinnedPanelLayoutEngine
          .pinnedPanelEdgeAt(scene.calculatedLayout, event.col, event.row)
          .map(PointerHitTarget.DockEdge(_))
      )

  def panelResizeFromDrag(drag: MouseDrag, state: AppState): Option[LayoutEngine.PinnedPanelDragResize] =
    state.runtime.viewportSize.flatMap(viewportSize =>
      LayoutEngine.pinnedPanelResizeFromDrag(state, viewportSize, drag.col, drag.row)
    )

  private def selectPinnedDirectoryRow(
    state: AppState,
    hit: PinnedDirectoryMouseHit,
    focusPanel: Boolean
  ): AppState =
    val withRow =
      replaceContent(
        state,
        hit.surface.id,
        SurfaceContent.DirectoryTree(hit.tree, Some(hit.row.path), hit.scroll)
      )
    if focusPanel then PanelFocusHistory.enter(withRow, hit.surface.id) else withRow

  /** Leaves `state` untouched (by reference) when the surface already shows `content`, so hovering along a row that is
    * already highlighted does not commit anything.
    */
  private[manager] def replaceContent(state: AppState, surfaceId: SurfaceId, content: SurfaceContent): AppState =
    if state.surfaceById(surfaceId).forall(_.content == content) then state
    else
      state.copy(runtime =
        state.runtime.copy(uiSurfaces =
          state.runtime.uiSurfaces.replacedWhere(_.id == surfaceId)(_.copy(content = content))
        )
      )

  /** Resolves hover/click against the directory tree's own `ResolvedSurfaceComposition` (issue #819, slice 4) -- the
    * same composition `PinnedPanelViewModel` paints from, via `SurfaceHitRegion.hitAt`, rather than a generic row-index
    * walk. A hit region is addressed by the filesystem path it represents (mirroring
    * `EditorContextMenuHitTesting.contextMenuHitAt`'s use of `ResolvedSurfaceComposition.hitAt`), so the matching
    * visible row is looked up by path rather than by row index.
    */
  private def pinnedDirectoryMouseHitAt(
    event: MouseInputEvent,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Option[PinnedDirectoryMouseHit] =
    state.runtime.viewportSize.flatMap { viewportSize =>
      val scene = authoritativeScene.forState(state, viewportSize)
      scene.workspace.reverseIterator
        .flatMap {
          case SceneNode(SceneNodeId.Surface(surfaceId), _, frameRect, _, _, _) =>
            for
              surface  <- state.surfaceById(surfaceId)
              position <- panelPosition(surface, state)
              (tree, selectedPath, scroll) <- surface.content match
                case SurfaceContent.DirectoryTree(tree, selectedPath, scroll) =>
                  Some((tree, selectedPath, scroll))
                case _ => None
              hitRegion <- DirectoryTreeSurfaceComposition
                .forTree(tree, selectedPath, scroll, frameRect)
                .hitAt(event.col.toDouble, event.row.toDouble)
              actionId <- hitRegion.actionId
              row      <- DirectoryTreeData.visibleRows(tree).find(_.path.toString == actionId.value)
              shownOffset = DirectoryTreeSurfaceComposition.shownScrollOffset(tree, selectedPath, scroll, frameRect)
            yield PinnedDirectoryMouseHit(surface, position, tree, row, scroll.copy(offset = shownOffset))
          case _ => None
        }
        .collectFirst { case hit => hit }
    }

  /** Resolves hover/click against the outline's own `ResolvedSurfaceComposition` (issue #819, slice 4) -- the same
    * composition `PinnedPanelViewModel` paints from, highlighting and scrolled as it is painted, via
    * `SurfaceHitRegion.hitAt`. `OutlineSurfaceComposition` only emits a hit region for a row
    * `PanelContentResolver.outlineRowViews` marked addressable, so `Horizontal`/`Compact` summary rows are unreachable.
    */
  private def pinnedOutlineMouseHitAt(
    event: MouseInputEvent,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Option[ListRowHit[Symbol]] =
    workspaceSurfaces(state, authoritativeScene)
      .flatMap { (surface, frameRect) =>
        surface.content match
          case SurfaceContent.Outline(symbols, active, scroll, _) =>
            val highlighted = active.orElse(cursorEntry(symbols, state))
            for
              hitRegion <- OutlineSurfaceComposition
                .forOutline(symbols, highlighted, frameRect, scroll)
                .hitAt(event.col.toDouble, event.row.toDouble)
              index  <- hitRegion.focusId.value.stripPrefix("outline-symbol-").toIntOption
              symbol <- symbols.lift(index)
            yield ListRowHit(
              surface,
              symbols,
              symbol.location,
              pinned(surface, frameRect, symbols.map(_.location), highlighted, scroll)
            )
          case _ => None
      }
      .nextOption()

  /** Resolves hover/click against the comments panel's own `ResolvedSurfaceComposition` (issue #819, slice 5), as
    * [[pinnedOutlineMouseHitAt]] does for the outline.
    */
  private def pinnedCommentsMouseHitAt(
    event: MouseInputEvent,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Option[ListRowHit[Symbol]] =
    workspaceSurfaces(state, authoritativeScene)
      .flatMap { (surface, frameRect) =>
        surface.content match
          case SurfaceContent.Comments(symbols, active, scroll) =>
            val highlighted = active.orElse(cursorEntry(symbols, state))
            for
              hitRegion <- CommentsSurfaceComposition
                .forComments(symbols, highlighted, frameRect, scroll)
                .hitAt(event.col.toDouble, event.row.toDouble)
              index  <- hitRegion.focusId.value.stripPrefix("comments-symbol-").toIntOption
              symbol <- symbols.lift(index)
            yield ListRowHit(
              surface,
              symbols,
              symbol.location,
              pinned(surface, frameRect, symbols.map(_.location), highlighted, scroll)
            )
          case _ => None
      }
      .nextOption()

  /** Resolves hover/click against the diagnostics panel's own `ResolvedSurfaceComposition` (issue #819, slice 4).
    * `DiagnosticsSurfaceComposition` only emits a hit region for a row `PanelContentResolver.diagnosticsRowViews`
    * marked addressable, so `Horizontal`/`Compact`'s summary rows and `Square`'s leading summary row are unreachable.
    */
  private def pinnedDiagnosticsMouseHitAt(
    event: MouseInputEvent,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Option[ListRowHit[Diagnostic]] =
    workspaceSurfaces(state, authoritativeScene)
      .flatMap { (surface, frameRect) =>
        surface.content match
          case SurfaceContent.Diagnostics(issues, active, scroll) =>
            for
              hitRegion <- DiagnosticsSurfaceComposition
                .forDiagnostics(issues, active, frameRect, scroll)
                .hitAt(event.col.toDouble, event.row.toDouble)
              index <- hitRegion.focusId.value.stripPrefix("diagnostics-issue-").toIntOption
              issue <- issues.lift(index)
            yield ListRowHit(
              surface,
              issues,
              issue.location,
              pinned(surface, frameRect, issues.map(_.location), active, scroll)
            )
          case _ => None
      }
      .nextOption()

  /** Every surface laid out in the workspace with the frame it is painted in, topmost first. */
  private def workspaceSurfaces(
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Iterator[(UiSurface, LayoutRect)] =
    state.runtime.viewportSize.iterator.flatMap { viewportSize =>
      authoritativeScene.forState(state, viewportSize).workspace.reverseIterator.flatMap {
        case SceneNode(SceneNodeId.Surface(surfaceId), _, frameRect, _, _, _) =>
          state.surfaceById(surfaceId).map(_ -> frameRect)
        case _ => None
      }
    }

  private def pinned(
    surface: UiSurface,
    frameRect: LayoutRect,
    locations: List[Location],
    highlighted: Option[Location],
    scroll: ListScroll
  ): ListScroll =
    ListPanelScrolling.pinned(
      scroll,
      locations,
      highlighted,
      ListPanelScrolling.viewportRows(surface.content, frameRect)
    )

  private def cursorEntry(symbols: List[Symbol], state: AppState): Option[Location] =
    state.activeCursorPosition.flatMap(DocumentNavigation.currentSymbol(symbols, _)).map(_.location)

  /** Both outline's and diagnostics' location-click reuse their own composition-based hit test directly (issue #819,
    * slice 4) rather than a second, parallel row lookup -- they need the exact same location their hover/click handlers
    * resolve.
    */
  private def pinnedLocationMouseHitAt(
    event: MouseInputEvent,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Option[Location] =
    pinnedOutlineMouseHitAt(event, state, authoritativeScene)
      .map(_.location)
      .orElse(pinnedDiagnosticsMouseHitAt(event, state, authoritativeScene).map(_.location))

  private def panelPosition(surface: UiSurface, state: AppState): Option[PanelPosition] =
    surface.presentation match
      case SurfacePresentation.Docked => state.persisted.layout.workspaceTree.flatMap(_.positionForSurface(surface.id))
      case _                          => None

  def textAreaInsetFromDrag(drag: MouseDrag, state: AppState): Option[TextAreaInsetDrag] =
    state.runtime.viewportSize.flatMap { viewportSize =>
      val layout = LayoutEngine.calculateLayoutWithUI(state, viewportSize)
      textAreaInsetAt(drag, EditorLayoutContract.from(state, viewportSize, layout))
    }

  /** The text-area margin `event` lands in, and the inset a drag there would set -- the one region test the drag and
    * the hover pointer shape share.
    */
  def textAreaInsetAt(event: MouseInputEvent, contract: EditorLayoutContract): Option[TextAreaInsetDrag] =
    contract.panesInOrder.view.flatMap((_, pane) => textAreaInsetIn(event, pane)).headOption

  /** The margin of one pane `event` lands in. The setting is shared by every pane, so what a drag sets is the share of
    * the pane it started in.
    */
  private def textAreaInsetIn(event: MouseInputEvent, pane: EditorPaneLayout): Option[TextAreaInsetDrag] =
    val col           = event.col
    val row           = event.row
    val paneRect      = pane.paneRect
    val paneWidth     = paneRect.width.max(1).toDouble
    val contentTop    = pane.topSpacerRect.y
    val contentBottom = paneRect.bottom
    val contentHeight = (contentBottom - contentTop).max(1).toDouble
    val withinPaneY   = row >= paneRect.y && row < paneRect.bottom
    val withinBandX   = col >= pane.topSpacerRect.x && col < pane.topSpacerRect.right

    if withinPaneY && col >= pane.leftSpacerRect.x && col < pane.leftSpacerRect.right then
      Some(TextAreaInsetDrag.Left((col - paneRect.x) / paneWidth))
    else if withinPaneY && col >= pane.rightSpacerRect.x && col < pane.rightSpacerRect.right then
      Some(TextAreaInsetDrag.Right((paneRect.right - col) / paneWidth))
    else if withinBandX && row >= pane.topSpacerRect.y && row < pane.topSpacerRect.bottom then
      Some(TextAreaInsetDrag.Top((row - contentTop) / contentHeight))
    else if withinBandX && row >= pane.bottomSpacerRect.y && row < pane.bottomSpacerRect.bottom then
      Some(TextAreaInsetDrag.Bottom((contentBottom - row) / contentHeight))
    else None
