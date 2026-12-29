package com.serenity.text

import com.serenity.text.TextEditing.CharacterSource

/** Which idea of a word a buffer moves, deletes and selects by. Code keeps its punctuation stops and identifier parts;
  * prose ([[ProseWordMotion]]) moves by what lies between spaces, and its small steps are code's word stops.
  */
enum WordStyle:
  case Code, Prose

  def previous(source: CharacterSource, offset: Int): Int =
    this match
      case Code  => TextEditing.previousWordBoundary(source, offset)
      case Prose => ProseWordMotion.previous(source, offset)

  def next(source: CharacterSource, offset: Int): Int =
    this match
      case Code  => TextEditing.nextWordBoundary(source, offset)
      case Prose => ProseWordMotion.next(source, offset)

  /** The step Ctrl+Alt+Arrow takes: an identifier's part in code, and code's word in prose. */
  def previousSmall(source: CharacterSource, offset: Int): Int =
    this match
      case Code  => TextEditing.previousSubWordBoundary(source, offset)
      case Prose => TextEditing.previousWordBoundary(source, offset)

  def nextSmall(source: CharacterSource, offset: Int): Int =
    this match
      case Code  => TextEditing.nextSubWordBoundary(source, offset)
      case Prose => TextEditing.nextWordBoundary(source, offset)

  def deleteBackwardFrom(source: CharacterSource, caret: Int): Int =
    this match
      case Code  => TextEditing.previousWordBoundary(source, caret)
      case Prose => ProseWordMotion.deleteBackwardFrom(source, caret)

  def deleteForwardTo(source: CharacterSource, caret: Int): Int =
    this match
      case Code  => TextEditing.nextWordBoundary(source, caret)
      case Prose => ProseWordMotion.deleteForwardTo(source, caret)
