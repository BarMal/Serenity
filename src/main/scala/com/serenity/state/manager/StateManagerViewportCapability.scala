package com.serenity.state.manager

import cats.effect.IO
import com.serenity.state.models.*
import com.serenity.state.reducers.ReducerResult
import com.serenity.ui.layout.ViewportSize

final private[manager] class StateManagerViewportCapability(
    modelCommit: ModelCommit,
    logger: org.typelevel.log4cats.Logger[IO]
):

  private def commit(reduce: AppState => ReducerResult): IO[Unit] =
    modelCommit.currentState.flatMap(state => modelCommit.commitState(reduce(state).state, state))

  def handleViewportResize(newSize: ViewportSize): IO[Unit] =
    logger.debug(s"Handling viewport resize to ${newSize.width}x${newSize.height}") >>
      commit(ViewportStateReducer.resize(newSize, _))
