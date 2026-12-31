package com.serenity.state.manager

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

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

  /** Prefetches into `scene`, for the inputs its latest frame drew with, wrapping through `wrapCache`, and hands the
    * latest one to `warm` once the user has paused ([[thenWarming]]). While Go to Line is open, that is the page it
    * leads to ([[JumpAhead]]).
    */
  def into(
    wrapCache: WrappedLineCache,
    scene: AuthoritativeUiScene,
    warm: SceneAhead.Warmer = SceneAhead.leaveAsLaidOut
  )(using Balance): WrapAhead =
    WrapAhead.both(observed(wrapCache, scene, _ => (), warm), JumpAhead.into(wrapCache, scene, warm))

  /** As [[into]], telling `onPrepared` of each state a scene was laid out ahead from, once it has been. */
  def observed(
    wrapCache: WrappedLineCache,
    scene: AuthoritativeUiScene,
    onPrepared: AppState => Unit,
    warm: SceneAhead.Warmer = SceneAhead.leaveAsLaidOut
  )(using Balance): WrapAhead =
    thenWarming(
      state =>
        val page = predictedPageDown(state, wrapCache).flatMap(scene.prepareAhead)
        onPrepared(state)
        page
      ,
      warm
    )

  /** How long commits stay quiet before a page laid out ahead is worked on further, when no page move said so sooner.
    * Longer than [[WrapAhead.QuietPeriod]] so the frame the last commit asked for has been drawn.
    */
  private[manager] val WarmingQuiet: FiniteDuration = 100.millis

  /** Lays pages out with `layOut` as [[scheduled]] does, and hands the latest to `warm` once commits have been quiet
    * for longer or, after a page move, once that page is on screen: started with the move, the work took cores from the
    * page's own frame, and a held PageDown's slowest frames were a sixth slower.
    */
  private[manager] def thenWarming[Page](
    layOut: AppState => Option[Page],
    warm: (Page, () => Boolean) => Unit,
    timer: QuietTimer = QuietTimer.shared,
    executor: Executor = LayoutAheadExecutor.shared
  ): WrapAhead =
    val latest   = new AtomicReference[Option[AppState]](None)
    val laidOut  = new AtomicReference[Option[(AppState, Option[Page])]](None)
    val warmed   = new AtomicReference[Option[AppState]](None)
    val failures = WrapAhead.PrepareFailures.logging()
    def pageFor(state: AppState): Option[Page] =
      val page = layOut(state)
      laidOut.set(Some(state -> page))
      page
    def warmPageOf(state: AppState): Unit =
      if !warmed.getAndSet(Some(state)).exists(_ eq state) then
        laidOut.get
          .collect { case (done, page) if done eq state => page }
          .getOrElse(pageFor(state))
          .foreach(warm(_, () => latest.get.exists(_ eq state)))
    val layingOut    = scheduled(state => pageFor(state): Unit, timer, executor, failures = failures)
    val whenQuiet    = WrapAhead.prefetching(warmPageOf, timer, executor, WarmingQuiet, failures)
    val lastPageMove = new AtomicReference[Option[AppState]](None)
    new WrapAhead:
      def after(state: AppState): Unit =
        val before = latest.getAndSet(Some(state))
        lastPageMove.set(Option.when(before.exists(pagedTo(_, state)))(state))
        layingOut.after(state)
        whenQuiet.after(state)

      override def onceShown(state: AppState): Option[() => Unit] =
        Option.when(lastPageMove.get.exists(_ eq state)) { () =>
          if latest.get.exists(_ eq state) then executor.execute(() => WrapAhead.reporting(warmPageOf, state, failures))
        }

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
    executor: Executor = LayoutAheadExecutor.shared,
    quiet: FiniteDuration = WrapAhead.QuietPeriod,
    failures: WrapAhead.PrepareFailures = WrapAhead.PrepareFailures.logging()
  ): WrapAhead =
    val whenQuiet = WrapAhead.prefetching(prepare, timer, executor, quiet, failures)
    val previous  = new AtomicReference[Option[AppState]](None)
    state =>
      if previous.getAndSet(Some(state)).exists(pagedTo(_, state)) then
        executor.execute(() => WrapAhead.reporting(prepare, state, failures))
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
