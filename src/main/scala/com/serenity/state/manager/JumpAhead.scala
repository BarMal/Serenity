package com.serenity.state.manager

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import com.serenity.keystroke.events.ModalSubmit
import com.serenity.state.components.{ComponentResult, ModalComponent}
import com.serenity.state.models.{AppState, Modal, ModalType, SurfaceContent, TextPrompt, TextPromptPurpose}
import com.serenity.ui.layout.WrappedLineCache

/** Lays out, while a number is typed into Go to Line, the page Enter would show. Half of a jump to text nobody had seen
  * went on laying that text out for the first time, and the number says where it is before Enter does.
  *
  * Each number replaces the one before it, so pages are laid out one at a time: a slow machine is never left with
  * several of them to finish, only the newest. Escape leaves a page in the caches that no frame asks for.
  */
object JumpAhead:

  /** Longer than [[WrapAhead.QuietPeriod]]: at that, a number typed quickly had a page laid out for each digit, and the
    * frames of the digits after it were slower for it.
    */
  private[manager] val TypingPause: FiniteDuration = 100.millis

  /** Lays pages out into `scene`, wrapping through `wrapCache`, and hands each to `warm`. */
  def into(wrapCache: WrappedLineCache, scene: AuthoritativeUiScene, warm: SceneAhead.Warmer): WrapAhead =
    oneAtATime((state, current) => predicted(state, wrapCache).flatMap(scene.prepareAhead).foreach(warm(_, current)))

  /** The state Enter would commit, reduced as the prompt reduces it. `None` unless the focused prompt is Go to Line
    * with a line to go to: any other prompt's answer does more than move the view, so it is never reduced ahead of
    * Enter.
    */
  def predicted(state: AppState, wrapCache: WrappedLineCache): Option[AppState] =
    Option.when(isJumpTyped(state))(state).flatMap { asked =>
      ModalComponent(ModalType.TextPrompt, wrapCache).processEvent(ModalSubmit, asked) match
        case ComponentResult.ReducerUpdate(result) => Some(result.state)
        case _                                     => None
    }

  private def isJumpTyped(state: AppState): Boolean =
    state.activeSurface.map(_.content) match
      case Some(SurfaceContent.ModalWorkflow(Modal.TextPrompt(TextPrompt(_, field, TextPromptPurpose.GotoLine)))) =>
        field.text.toIntOption.exists(_ > 0)
      case _ => false

  /** Whether a page is being laid out, and the state to lay out after it. */
  private enum Work:
    case Idle
    case Busy(next: Option[AppState])

  /** Runs `layOut` for the latest state that has a jump typed, once commits have been quiet for `quiet`. It is told, as
    * it goes, whether that state is still the latest.
    */
  private[manager] def oneAtATime(
    layOut: (AppState, () => Boolean) => Unit,
    timer: QuietTimer = QuietTimer.shared,
    executor: Executor = LayoutAheadExecutor.shared,
    quiet: FiniteDuration = TypingPause,
    failures: WrapAhead.PrepareFailures = WrapAhead.PrepareFailures.logging()
  ): WrapAhead =
    val latest  = AtomicReference[Option[AppState]](None)
    val pending = AtomicReference[() => Unit](() => ())
    val work    = AtomicReference[Work](Work.Idle)

    def isLatest(state: AppState): Boolean = latest.get.exists(_ eq state)

    def start(state: AppState): Unit = executor.execute { () =>
      if isLatest(state) then WrapAhead.reporting(layOut(_, () => isLatest(state)), state, failures)
      work.getAndUpdate {
        case Work.Busy(Some(_)) => Work.Busy(None)
        case _                  => Work.Idle
      } match
        case Work.Busy(Some(next)) => start(next)
        case _                     => ()
    }

    def ask(state: AppState): Unit =
      work.getAndUpdate {
        case Work.Idle    => Work.Busy(None)
        case Work.Busy(_) => Work.Busy(Some(state))
      } match
        case Work.Idle    => start(state)
        case Work.Busy(_) => ()

    state =>
      latest.set(Some(state))
      val cancel = if isJumpTyped(state) then timer.after(quiet)(() => ask(state)) else () => ()
      pending.getAndSet(cancel)()
