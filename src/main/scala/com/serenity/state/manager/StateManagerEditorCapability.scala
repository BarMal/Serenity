package com.serenity.state.manager

import cats.effect.IO
import com.serenity.state.models.*
import com.serenity.ui.layout.*

final private[manager] class StateManagerEditorCapability(
    modelCommit: ModelCommit,
    operations: StateManagerOperationBoundary
):

  def getModel: IO[Model] = modelCommit.model

  def getCurrentState: IO[AppState] = modelCommit.currentState

  def updateStateValidated(update: AppState => AppState): IO[Unit] =
    operations.dispatch(modelCommit.commitTransition(update))

  def createPane(bufferId: Option[BufferId] = None): IO[PaneId] =
    operations.dispatch(modelCommit.commitTransitionReturning { state =>
      EditorTransitions.paneInserted(
        state,
        state.persisted.layout.orderedPaneIds.lastOption,
        bufferId,
        SplitAxis.Horizontal
      )
    })

  def switchToPane(paneId: PaneId): IO[Unit] =
    operations.dispatch(
      modelCommit.commitTransition(state => EditorTransitions.paneSwitched(state, paneId).getOrElse(state))
    )

  def getTabOrder(): IO[List[PaneId]] =
    modelCommit.currentState.map(_.persisted.layout.orderedPaneIds)
