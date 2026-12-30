package com.serenity.state.manager

import com.serenity.keystroke.events.ResizeEvent
import com.serenity.state.models.AppState
import com.serenity.state.reducers.ReducerResult
import com.serenity.ui.layout.WrappedLineCache

/** Minimal state boundary for resize routing. */
private[manager] trait ResizeEventPort:
  def applyReducerResult(result: ReducerResult, fallbackState: AppState): cats.effect.IO[Unit]

/** Routes resize transitions without depending on command, workflow, or runtime services. */
final private[manager] class ResizeEventHandler(
    port: ResizeEventPort,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
):

  def apply(event: ResizeEvent, previousState: AppState): cats.effect.IO[Unit] =
    port.applyReducerResult(EventPipelineTransitions.resized(event, previousState, wrapCache), previousState)
