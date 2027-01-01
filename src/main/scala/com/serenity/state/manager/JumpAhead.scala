package com.serenity.state.manager

import java.util.concurrent.Executor
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import com.serenity.command.{CommandIntent, NavigationIntent}
import com.serenity.keystroke.events.{ModalSubmit, PanelInputEvent}
import com.serenity.state.components.{ComponentResult, ModalComponent, PinnedPanelComponent}
import com.serenity.state.models.{AppState, Modal, ModalType, SurfaceContent, TextPrompt, TextPromptPurpose}
import com.serenity.state.reducers.{AppEffect, ReducerResult}
import com.serenity.ui.layout.{PanelPosition, WrappedLineCache}

/** Lays out the page a jump in hand would show, before it is made: the line typed into Go to Line, the heading
  * highlighted in the outline or in Go to Heading, the next match in Find. Half of a jump to text nobody had seen went
  * on laying that text out for the first time, and each of these says where that is before Enter does.
  *
  * Each jump in hand replaces the one before it, so pages are laid out one at a time: a slow machine is never left with
  * several of them to finish, only the newest. Escape leaves a page in the caches that no frame asks for.
  */
object JumpAhead:

  /** Longer than [[WrapAhead.QuietPeriod]]: at that, a number typed quickly had a page laid out for each digit, and the
    * frames of the digits after it were slower for it.
    */
  private[manager] val TypingPause: FiniteDuration = 100.millis

  /** Lays pages out into `scene`, wrapping through `wrapCache`, and hands each to `warm`. */
  def into(wrapCache: WrappedLineCache, scene: AuthoritativeUiScene, warm: SceneAhead.Warmer): WrapAhead =
    val failures = WrapAhead.PrepareFailures.logging()
    def layOutView(target: AppState, current: () => Boolean): Unit =
      scene.prepareAhead(target).foreach(warm(_, current))
    val jumps = oneAtATime(
      (state, current) => predicted(state, wrapCache).foreach(layOutView(_, current)),
      failures = failures
    )
    new WrapAhead:
      def after(state: AppState): Unit = jumps.after(state)

      override def layOut(target: AppState): Unit =
        WrapAhead.reporting(layOutView(_, () => true), target, failures)

  /** What has focus and would jump on Enter. Nothing else is ever answered ahead of Enter: any other prompt's or list's
    * answer does more than move the view.
    */
  private enum Jump:
    case ToLine, ToMatch, ToHeading
    case ToOutlineRow(edge: PanelPosition)

  /** Read on every commit, so it looks no further than what has focus. */
  private def jumpIn(state: AppState): Option[Jump] =
    state.activeSurface.flatMap { surface =>
      surface.content match
        case SurfaceContent.ModalWorkflow(Modal.TextPrompt(TextPrompt(_, field, TextPromptPurpose.GotoLine))) =>
          Option.when(field.text.toIntOption.exists(_ > 0))(Jump.ToLine)
        case SurfaceContent.ModalWorkflow(find: Modal.Find) =>
          Option.when(find.query.text.nonEmpty && find.results.nonEmpty)(Jump.ToMatch)
        case SurfaceContent.ModalWorkflow(Modal.ListPicker(picker)) =>
          Option.when(picker.title == HeadingPicker.Title && !picker.searchPending && picker.pending.isEmpty)(
            Jump.ToHeading
          )
        case _: SurfaceContent.Outline =>
          state.persisted.layout.workspaceTree.flatMap(_.positionForSurface(surface.id)).map(Jump.ToOutlineRow(_))
        case _ => None
    }

  /** The state the jump in hand would commit, reduced as Enter reduces it, or `None` when there is none in the document
    * the pane shows. What Enter also records or runs is left to Enter.
    */
  def predicted(state: AppState, wrapCache: WrappedLineCache): Option[AppState] =
    jumpIn(state).flatMap {
      case Jump.ToLine => moved(ModalComponent(ModalType.TextPrompt, wrapCache).processEvent(ModalSubmit, state), state)
      case Jump.ToMatch => moved(ModalComponent(ModalType.Find, wrapCache).processEvent(ModalSubmit, state), state)
      case Jump.ToHeading =>
        ModalComponent(ModalType.ListPicker, wrapCache).processEvent(ModalSubmit, state) match
          case ComponentResult.ReducerUpdate(ReducerResult(closed, List(AppEffect.ExecuteCommand(command)))) =>
            command.intent match
              case CommandIntent.Navigation(NavigationIntent.GoToBufferLine(bufferId, line)) =>
                NavigationTransitions.previewOfLine(closed, bufferId, line)(using wrapCache)
              case _ => None
          case _ => None
      case Jump.ToOutlineRow(edge) =>
        moved(PinnedPanelComponent(edge, wrapCache).processEvent(PanelInputEvent.Activate, state), state)
    }

  /** The state `result` leaves, when that is all it does. */
  private def moved(result: ComponentResult, from: AppState): Option[AppState] =
    result match
      case ComponentResult.ReducerUpdate(ReducerResult(state, Nil)) => Some(state)
      case ComponentResult.StateChange(update)                      => Some(update(from))
      case _                                                        => None

  /** Whether a page is being laid out, and the state to lay out after it. */
  private enum Work:
    case Idle
    case Busy(next: Option[AppState])

  /** Runs `layOut` for the latest state that has a jump in hand, once commits have been quiet for `quiet`. It is told,
    * as it goes, whether that state is still the latest.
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
      val cancel = if jumpIn(state).isDefined then timer.after(quiet)(() => ask(state)) else () => ()
      pending.getAndSet(cancel)()
