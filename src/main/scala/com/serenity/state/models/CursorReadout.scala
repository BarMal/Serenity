package com.serenity.state.models

import java.util.Locale

import com.serenity.lsp.model.DiagnosticSeverity

/** One thing the cursor readout (#3225) can say about where the caret rests. */
enum ReadoutItem:
  case Selection(words: Int, characters: Int)
  case SelectionLines(lines: Int, characters: Int)

  /** The heading the caret is under in prose, or the function or type it is inside in code. */
  case Enclosing(name: String)
  case Spelling(words: List[String])
  case Problem(severity: DiagnosticSeverity, message: String)

  def text: String =
    this match
      case Selection(words, characters)      => s"${counted(words, "word")}, ${counted(characters, "character")}"
      case SelectionLines(lines, characters) => s"${counted(lines, "line")}, ${counted(characters, "character")}"
      case Enclosing(name)                   => name
      case Spelling(words)                   => s"Spelling: ${words.mkString(", ")}"
      case Problem(severity, message)        => s"$severity: $message"

  private def counted(count: Int, noun: String): String =
    s"${String.format(Locale.ROOT, "%,d", Integer.valueOf(count))} $noun${if count == 1 then "" else "s"}"

/** Where the caret was when a readout was read: it shows only while the caret is still there, in the same text. */
final case class ReadoutAnchor(
    bufferId: BufferId,
    contentVersion: Long,
    cursor: CursorPosition,
    selectionAnchor: Option[CursorPosition]
)

/** The readout at rest (#3225): the most useful item, and how many more there were to say. Never persisted. */
final case class CursorReadout(anchor: ReadoutAnchor, item: ReadoutItem, more: Int):

  def text: String = if more > 0 then s"${item.text} · +$more" else item.text

object CursorReadout:

  def of(anchor: ReadoutAnchor, ranked: List[ReadoutItem]): Option[CursorReadout] =
    ranked.headOption.map(CursorReadout(anchor, _, ranked.size - 1))
