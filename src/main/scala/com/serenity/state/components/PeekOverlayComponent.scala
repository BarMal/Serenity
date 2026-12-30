package com.serenity.state.components

import com.serenity.keystroke.events.*
import com.serenity.state.models.AppState

class PeekOverlayComponent() extends TypedFocusedComponent[PeekInputEvent]:

  protected def decodeEvent(event: Event): Option[PeekInputEvent] =
    PeekInputEvent.fromEvent(event)

  protected def processTypedEvent(event: PeekInputEvent, currentState: AppState): ComponentResult =
    event match
      case PeekInputEvent.Dismiss =>
        ComponentResult.dismiss
      case PeekInputEvent.Navigate(_) | PeekInputEvent.Accept | PeekInputEvent.OtherInput | PeekInputEvent.Letter(_) =>
        ComponentResult.composite(ComponentResult.dismiss, ComponentResult.unhandled)
