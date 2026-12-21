package com.serenity.state.components

import com.serenity.keystroke.events.{
  Enter,
  Escape,
  Event,
  MoveDown,
  MoveLeft,
  MoveRight,
  MoveUp,
  NewLine,
  ReverseTabKey,
  TabKey
}
import com.serenity.state.models.{AppState, NoticePrompt, SurfaceContent}
import com.serenity.state.reducers.NoticeReducer

/** Keyboard handling for a question notice that has focus: Left/Right or Tab/Shift+Tab move the highlight, Up/Down step
  * between questions, Enter chooses the highlighted action and Escape dismisses the question. While it has focus it is
  * the only thing that receives keys: every other key is swallowed, never passed on to the editor.
  */
class NoticePromptComponent extends TypedFocusedComponent[Event]:

  protected def decodeEvent(event: Event): Option[Event] = Some(event)

  protected def processTypedEvent(event: Event, currentState: AppState): ComponentResult =
    focusedPrompt(currentState).fold(ComponentResult.unhandled) { prompt =>
      event match
        case MoveRight | TabKey       => ComponentResult.updateState(NoticeReducer.highlighted(_, prompt.id, 1))
        case MoveLeft | ReverseTabKey => ComponentResult.updateState(NoticeReducer.highlighted(_, prompt.id, -1))
        case Enter | NewLine =>
          prompt.highlighted.fold(ComponentResult.noChange) { index =>
            ComponentResult.reducerResult(NoticeReducer.answered(currentState, prompt.id, Some(index)))
          }
        case MoveDown => ComponentResult.updateState(NoticeReducer.focusStepped(_, 1))
        case MoveUp   => ComponentResult.updateState(NoticeReducer.focusStepped(_, -1))
        case Escape   => ComponentResult.reducerResult(NoticeReducer.answered(currentState, prompt.id, None))
        case _        => ComponentResult.noChange
    }

  private def focusedPrompt(state: AppState): Option[NoticePrompt] =
    state.activeSurface.flatMap { surface =>
      surface.content match
        case SurfaceContent.Notice(notice, _) => notice.prompt
        case _                                => None
    }
