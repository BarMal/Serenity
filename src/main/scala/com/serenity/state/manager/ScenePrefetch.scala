package com.serenity.state.manager

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.FiniteDuration
import scala.util.Try

import com.serenity.keystroke.events.PageDown
import com.serenity.rope.Balance
import com.serenity.state.components.{ComponentResult, EditorPaneComponent}
import com.serenity.state.models.{AppState, Focus}
import com.serenity.ui.layout.WrappedLineCache

/** Lays out, off the input path, the scene a PageDown at the focused pane would show, so the frame that PageDown draws
  * finds it published under its own key. Most of a PageDown frame onto an unseen page was building that scene (#2489).
  *
  * It runs where [[WrapAhead]] does, once commits have been quiet, and also at once after a page move, so a held key's
  * next page is laid out while the current one is shown. A newer commit replaces a pending run. A prediction that the
  * next commit does not match is a scene no frame asks for: [[AuthoritativeUiScene.prepareAhead]] tells the scroll
  * counting nothing and leaves every frame's own choice of scene alone.
  */
object ScenePrefetch:

  /** Prefetches into `scene`, for the inputs its latest frame drew with, wrapping through `wrapCache`, and hands each
    * scene to `warm` once it is published.
    */
  def into(
    wrapCache: WrappedLineCache,
    scene: AuthoritativeUiScene,
    warm: SceneAhead.Warmer = SceneAhead.leaveAsLaidOut
  )(using Balance): WrapAhead =
    observed(wrapCache, scene, _ => (), warm)

  /** As [[into]], telling `onPrepared` of each state a scene was laid out ahead from, once it has been. */
  def observed(
    wrapCache: WrappedLineCache,
    scene: AuthoritativeUiScene,
    onPrepared: AppState => Unit,
    warm: SceneAhead.Warmer = SceneAhead.leaveAsLaidOut
  )(using Balance): WrapAhead =
    val latest = new AtomicReference[Option[AppState]](None)
    val prefetch = scheduled { state =>
      predictedPageDown(state, wrapCache)
        .flatMap(scene.prepareAhead)
        .foreach(warm(_, () => latest.get.exists(_ eq state)))
      onPrepared(state)
    }
    state =>
      latest.set(Some(state))
      prefetch.after(state)

  /** The state a PageDown at the focused editor pane would commit, reduced as that pane reduces it. */
  def predictedPageDown(state: AppState, wrapCache: WrappedLineCache)(using Balance): Option[AppState] =
    state.persisted.focus match
      case Focus.EditorPane(paneId) if state.persisted.layout.editorPanes.contains(paneId) =>
        EditorPaneComponent(paneId, wrapCache).processEvent(PageDown, state) match
          case ComponentResult.ReducerUpdate(result) => Some(result.state)
          case _                                     => None
      case _ => None

  private[manager] def scheduled(
    prepare: AppState => Unit,
    timer: QuietTimer = QuietTimer.shared,
    executor: Executor = ScrollCountExecutor.shared,
    quiet: FiniteDuration = WrapAhead.QuietPeriod
  ): WrapAhead =
    val whenQuiet = WrapAhead.prefetching(prepare, timer, executor, quiet)
    val previous  = new AtomicReference[Option[AppState]](None)
    state =>
      if previous.getAndSet(Some(state)).exists(pagedTo(_, state)) then
        executor.execute(() => Try(prepare(state)): Unit)
      whenQuiet.after(state)

  /** Whether the focused pane moved by at least half a screen: a page move, not a step or an edit. */
  private def pagedTo(before: AppState, after: AppState): Boolean =
    val shown = (state: AppState) =>
      state.persisted.focus match
        case Focus.EditorPane(paneId) =>
          state.persisted.layout.editorPanes
            .get(paneId)
            .flatMap(_.bufferId)
            .flatMap(state.persisted.buffers.get)
            .map(_.viewport)
        case _ => None
    shown(before)
      .zip(shown(after))
      .exists((was, now) => math.abs(now.topLine - was.topLine) * 2 >= was.visibleLines.max(1))
