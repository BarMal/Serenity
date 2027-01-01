package com.serenity.state.reducers

import com.serenity.command.CommandRegistry
import com.serenity.keystroke.events.{Event, OpenFind, OpenGotoLine, OpenReplace}
import com.serenity.state.models.{AppState, KeyNotices}

/** A key bound to a document-only dialog says to open or create a document when none is open, as its command does from
  * the menu or the palette, rather than doing nothing.
  */
object NoDocumentRequestReducer:

  def refuses(event: Event, state: AppState): Boolean =
    state.activeBuffer.isEmpty && commandFor(event).nonEmpty

  def reduce(event: Event, state: AppState, registry: CommandRegistry): ReducerResult =
    commandFor(event).flatMap(registry.findCommand) match
      case Some(command) =>
        ReducerResult.withEffect(state, AppEffect.ShowNotice(KeyNotices.openDocumentTo(s"use ${command.label}")))
      case None => ReducerResult.noEffects(state)

  private def commandFor(event: Event): Option[String] =
    event match
      case OpenFind     => Some("find")
      case OpenReplace  => Some("replace")
      case OpenGotoLine => Some("goto-line")
      case _            => None
