package com.serenity.state.models

import scala.annotation.tailrec

/** Columns `start` until `end` of `line` in `bufferId`: the word the caret is on. */
final case class HeldWord(bufferId: BufferId, line: Int, start: Int, end: Int)

/** The word being typed, which is held back from its spell-check mark until the caret leaves it. Only typing holds a
  * word, so the key that lands in a commit says what it may do: [[Typed]] holds the word the caret ends on, and
  * [[Deleting]] keeps a held word while the caret is still on it. Every commit settles those into [[Held]] or [[Idle]]
  * ([[settled]]); a held word is let go by any commit that moves the caret off it or changes its text another way, such
  * as an undo.
  */
enum WordInProgress:
  case Idle
  case Typed
  case Deleting(word: HeldWord)
  case Held(word: HeldWord)

object WordInProgress:

  /** `state` with a typed key in an editor pane marked, for its commit to hold the word the caret ends on. */
  def typed(state: AppState): AppState =
    if state.runtime.wordInProgress == Typed then state
    else state.copy(runtime = state.runtime.copy(wordInProgress = Typed))

  /** `state` with a deletion in an editor pane marked, for its commit to keep a held word the caret is still on. */
  def deleting(state: AppState): AppState =
    state.runtime.wordInProgress match
      case Held(word) => state.copy(runtime = state.runtime.copy(wordInProgress = Deleting(word)))
      case _          => state

  /** `after`, a commit over `before`, with the word in progress settled against where its caret now is. */
  def settled(before: AppState, after: AppState): AppState =
    val current = after.runtime.wordInProgress
    val next = current match
      case Idle           => Idle
      case Typed          => onCaret(after).fold(Idle)(Held(_))
      case Deleting(word) => onCaret(after).filter(sameWord(word, _)).fold(Idle)(Held(_))
      case Held(word) =>
        if textChanged(before, after, word.bufferId) then Idle
        else onCaret(after).filter(sameWord(word, _)).fold(Idle)(Held(_))
    if next == current then after else after.copy(runtime = after.runtime.copy(wordInProgress = next))

  /** The word held in `state`, once settled. */
  def held(state: AppState): Option[HeldWord] =
    state.runtime.wordInProgress match
      case Held(word) => Some(word)
      case _          => None

  /** The word around `column` of `line`, as the columns it starts and ends at, or `None` off a word. */
  def wordAround(line: String, column: Int): Option[(Int, Int)] =
    val at = column.max(0).min(line.length)
    @tailrec def back(index: Int): Int =
      if index > 0 && isWordChar(line.charAt(index - 1)) then back(index - 1) else index
    @tailrec def ahead(index: Int): Int =
      if index < line.length && isWordChar(line.charAt(index)) then ahead(index + 1) else index
    val (start, end) = (back(at), ahead(at))
    Option.when(start < end)((start, end))

  private def isWordChar(char: Char): Boolean = Character.isLetterOrDigit(char) || char == '\'' || char == '’'

  private def sameWord(held: HeldWord, now: HeldWord): Boolean =
    held.bufferId == now.bufferId && held.line == now.line && held.start == now.start

  private def textChanged(before: AppState, after: AppState, bufferId: BufferId): Boolean =
    (before.persisted.buffers.get(bufferId), after.persisted.buffers.get(bufferId)) match
      case (Some(was), Some(now)) => was.document.content ne now.document.content
      case _                      => true

  private def onCaret(state: AppState): Option[HeldWord] =
    for
      paneId <- state.persisted.focus match
        case Focus.EditorPane(paneId) => Some(paneId)
        case _                        => None
      bufferId     <- state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId)
      buffer       <- state.persisted.buffers.get(bufferId)
      caret        <- buffer.editing.cursorPositions.headOption
      line         <- buffer.document.content.getLine(caret.line)
      (start, end) <- wordAround(line, caret.column)
    yield HeldWord(bufferId, caret.line, start, end)

end WordInProgress
