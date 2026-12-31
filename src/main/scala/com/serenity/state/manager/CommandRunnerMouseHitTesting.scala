package com.serenity.state.manager

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.command.{CommandRegistry, CommandRunnerSurface}
import com.serenity.config.AppConfigOps.*
import com.serenity.keystroke.events.*
import com.serenity.state.models.*
import com.serenity.state.reducers.*
import com.serenity.ui.layout.*

/** State the event pipeline exposes for hovering and clicking the command palette and its submenus, as a capability
  * record rather than a trait -- nothing here breaks a construction-order cycle (#1389), so mockability is the only
  * reason this needs an interface at all, and a record fakes trivially without one (#1017).
  */
final private[manager] case class CommandRunnerMouseHitTestingPort(
    reductions: ReductionCommit,
    authoritativeScene: AuthoritativeUiScene
)

/** Hit-tests hover/click against the open command palette (or its active submenu) and reduces the resulting
  * `CommandRunnerEvent`, independent of every other mouse target.
  */
final private[manager] class CommandRunnerMouseHitTesting(port: CommandRunnerMouseHitTestingPort):

  def handleCommandRunnerMouseHover(event: MouseInputEvent, state: AppState): IO[Boolean] =
    MouseTransition.commit(port.reductions)(
      CommandRunnerMouseHitTesting.hover(event, state, port.authoritativeScene)
    )

  def handleCommandRunnerMouseClick(click: MouseClick, state: AppState): IO[Boolean] =
    MouseTransition.commit(port.reductions)(
      CommandRunnerMouseHitTesting.click(click, state, port.authoritativeScene)
    )

private[manager] object CommandRunnerMouseHitTesting:

  def hover(event: MouseInputEvent, state: AppState, authoritativeScene: AuthoritativeUiScene): Transition[Boolean] =
    commandRunnerSelectionAt(event, state, authoritativeScene) match
      case Some(selectEvent) => reduce(selectEvent).as(true)
      case None              => Transition.pure(false)

  /** A click selects the row under the pointer, then submits it, exactly as Enter would after moving to it. */
  def click(click: MouseClick, state: AppState, authoritativeScene: AuthoritativeUiScene): Transition[Boolean] =
    commandRunnerSelectionAt(click, state, authoritativeScene) match
      case Some(selectEvent) => (reduce(selectEvent) *> reduce(RunnerSubmit)).as(true)
      case None              => Transition.pure(false)

  private def reduce(event: CommandRunnerEvent): Transition[Unit] =
    Transition.get.flatMap(current =>
      CommandRunnerReducer.reduce(event, current, CommandRegistry.withToggleUI).toTransition
    )

  private def commandRunnerSelectionAt(
    event: MouseInputEvent,
    state: AppState,
    authoritativeScene: AuthoritativeUiScene
  ): Option[CommandRunnerEvent] =
    val surfaces = state.commandRunnerSurface.toList
    if surfaces.isEmpty then None
    else
      state.runtime.viewportSize.flatMap { viewportSize =>
        val scene = authoritativeScene.forState(state, viewportSize)
        surfaces.view
          .flatMap(surface => commandRunnerSelectionForSurface(event, surface, scene, state))
          .headOption
      }

  /** Resolves a hover/click against the open command palette (or its drilled-in settings group) through
    * `CommandRunnerSurfaceComposition`'s own `hitAt` -- the same resolved plan the renderer paints from (issue #819,
    * slice 2), so a row can no longer be painted at one position and hit-tested at another. A pixel event is turned
    * into fractional cells, less the floating offset the overlay is drawn at, rather than measured against a second,
    * separately computed geometry.
    */
  private def commandRunnerSelectionForSurface(
    event: MouseInputEvent,
    surface: UiSurface,
    scene: UiSceneSnapshot,
    state: AppState
  ): Option[CommandRunnerEvent] =
    surface.content match
      case SurfaceContent.CommandPalette(runner) =>
        val (col, row) =
          pointerCells(event, state, scene.calculatedLayout.floatingOverlayOffsetRows.getOrElse(surface.id, 0.0))
        for
          node <- scene.nodesInPaintOrder.find(_.id == SceneNodeId.Surface(surface.id))
          hit <- CommandRunnerSurfaceComposition
            .forRunner(
              runner,
              node.frameRect,
              state.persisted.config.effectiveCommandRunnerItemGapRows,
              SurfaceFrameLayout.itemTargetRowsFor(surface.content, state),
              showKeyHints = state.persisted.config.surfaceConfig.commandRunnerShowKeyHints,
              headerGap = SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
            )
            .hitAt(col, row)
          index <- CommandRunnerSurfaceComposition.absoluteIndexOf(hit.focusId)
        yield runner.surface match
          case CommandRunnerSurface.Settings(_, drilled) if drilled.nonEmpty => RunnerSelectSubmenuItem(index)
          case _                                                             => RunnerSelectVisibleItem(index)
      case _ =>
        None

  /** Where the pointer is in the composition's cell coordinates: the cell itself for a cell event, and for a pixel
    * event the exact fractional position, with the overlay's floating offset taken back out.
    */
  private def pointerCells(event: MouseInputEvent, state: AppState, floatingOffsetRows: Double): (Double, Double) =
    (event.pixelX, event.pixelY) match
      case (Some(pixelX), Some(pixelY)) =>
        val metrics  = MouseHitTestGeometry.floatingCellMetrics(state)
        val offsetPx = FloatingSurfaceGeometry.signedRowOffsetPixels(floatingOffsetRows, metrics)
        (pixelX.toDouble / metrics.charWidth, (pixelY - offsetPx) / metrics.lineHeight)
      case _ => (event.col.toDouble, event.row.toDouble)
