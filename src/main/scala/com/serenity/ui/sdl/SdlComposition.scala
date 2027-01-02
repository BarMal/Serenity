package com.serenity.ui.sdl

import com.serenity.keystroke.events.{ImeCancelled, ImeCommit, ImeComposing, ImeEvent}
import com.serenity.state.models.CompositionClause

/** Where an input method is with its text (#2380). SDL reports a commit and the pre-edit in the order the compositor
  * sent them, which does not say what the commit did to the pre-edit: the one just seen may be the text now committed,
  * or the next word already begun. What follows in the same batch of events does say, so an answer that depends on it
  * is owed until then, and [[settle]] gives it.
  */
private[sdl] enum SdlComposition:
  case Idle
  case Composing(preEdit: ImeComposing)

  /** The pre-edit was cleared: for a commit still to come, or because it was dropped. */
  case Cleared

  /** Text was committed with this pre-edit showing. SDL reports an empty one after the commit unless it goes on. */
  case Committed(preEdit: ImeComposing)

private[sdl] object SdlComposition:

  /** An `SDL_TextEditingEvent`: the whole pre-edit, with the selected part or the caret counted in characters. */
  def edited(state: SdlComposition, text: String, start: Int, length: Int): (SdlComposition, List[ImeEvent]) =
    if text.nonEmpty then
      val preEdit = composing(text, start, length)
      (Composing(preEdit), List(preEdit))
    else
      state match
        case Composing(_)        => (Cleared, Nil)
        case Committed(_) | Idle => (Idle, Nil)
        case Cleared             => (Cleared, Nil)

  /** Text the input method has finished with, or `None` when there is no composition and it was simply typed. */
  def committed(state: SdlComposition, text: String): Option[(SdlComposition, ImeEvent)] =
    state match
      case Idle               => None
      case Cleared            => Some((Idle, ImeCommit(text)))
      case Composing(preEdit) => Some((Committed(preEdit), ImeCommit(text)))
      case Committed(preEdit) => Some((Committed(preEdit), ImeCommit(text)))

  /** What is owed once no more events of the batch, or a different kind of input, can change it. */
  def settle(state: SdlComposition): (SdlComposition, List[ImeEvent]) =
    state match
      case Cleared             => (Idle, List(ImeCancelled))
      case Committed(preEdit)  => (Composing(preEdit), List(preEdit))
      case Idle | Composing(_) => (state, Nil)

  /** The window can no longer be typed into, so nothing will finish the composition. */
  def abandoned(state: SdlComposition): List[ImeEvent] = if state == Idle then Nil else List(ImeCancelled)

  private def composing(text: String, start: Int, length: Int): ImeComposing =
    val characters     = text.codePointCount(0, text.length)
    def at(count: Int) = text.offsetByCodePoints(0, count.max(0).min(characters))
    val (from, until)  = (at(start), at(start + length.max(0)))
    val marks          = List(0, from, until, text.length).distinct
    val clauses =
      if start < 0 || from == until then List(CompositionClause(0, text.length, false))
      else marks.zip(marks.drop(1)).map((begin, end) => CompositionClause(begin, end, begin == from))
    ImeComposing(text, clauses, Option.when(start >= 0)(until))
