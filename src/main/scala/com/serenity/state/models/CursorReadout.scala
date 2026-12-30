package com.serenity.state.models

import java.util.Locale

import cats.Monoid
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

  /** The readout to paint: the one read where the caret still rests, while the readout is on and nothing else is open
    * at the cursor.
    */
  def shown(state: AppState): Option[CursorReadout] =
    state.runtime.cursorReadout.filter(readout =>
      state.persisted.config.interfaceConfig.readout.enabled && anchorOf(state).contains(readout.anchor) &&
        !yielded(state)
    )

  /** The caret's line wherever the shown readout appears, changes or goes: the rest commits nothing else, so without it
    * no frame would show the readout. The frame finds the readout's own row by comparing its row overlays.
    */
  def damage(before: AppState, after: AppState): Damage =
    val (was, now) = (shown(before), shown(after))
    if was == now then Damage.Nothing
    else
      Monoid[Damage].combineAll(
        (was.toList ++ now.toList).map(readout =>
          Damage.BufferRows(readout.anchor.bufferId, Set(readout.anchor.cursor.line))
        )
      )

  /** Where the caret is in `state`, as a readout's anchor. */
  def anchorOf(state: AppState): Option[ReadoutAnchor] =
    state.activeBuffer.map { buffer =>
      val cursor = buffer.editing.cursors.head
      ReadoutAnchor(buffer.id, buffer.document.contentVersion, cursor.position, cursor.selectionAnchor)
    }

  /** Anything open at the cursor: a peek, completion, the contextual toolbar or a context menu. */
  private def yielded(state: AppState): Boolean =
    state.runtime.uiSurfaces.exists(surface =>
      surface.presentation match
        case SurfacePresentation.Floating(_, SurfacePlacement.AboveCursor | SurfacePlacement.BelowCursor) => true
        case _ =>
          surface.content match
            case SurfaceContent.ContextMenu(_) | SurfaceContent.ContextualToolbar(_) => true
            case _                                                                   => false
    )
