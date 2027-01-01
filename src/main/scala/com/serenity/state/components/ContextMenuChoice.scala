package com.serenity.state.components

import com.serenity.command.menu.EditorMenu
import com.serenity.command.{Command, CommandIntent, CommentsIntent, EditIntent, NavigationIntent}
import com.serenity.state.core.EditorState
import com.serenity.state.models.*

/** What choosing an item of a menu does, from the keyboard or the pointer alike. */
object ContextMenuChoice:

  /** The menu closed, focus back where it was before the menu opened, and a chosen document brought forward. */
  def closedOn(menu: ContextMenu, item: ContextMenuItem)(state: AppState): AppState =
    val closed    = state.withoutContextMenu
    val refocused = closed.copy(persisted = closed.persisted.copy(focus = menu.targetFocus))
    item.action match
      case ContextMenuAction.SwitchTo(bufferId) if refocused.persisted.buffers.contains(bufferId) =>
        EditorState.switchToBuffer(refocused, bufferId)
      case ContextMenuAction.Run(command) if actsAtPlace(command.intent) =>
        menu.clicked.fold(refocused)(cursorTaken(refocused, menu.targetFocus, _))
      case _ => refocused

  private def actsAtPlace(intent: CommandIntent): Boolean =
    intent match
      case CommandIntent.Lsp(_) | CommandIntent.Edit(EditIntent.ToggleLineComment) |
          CommandIntent.Navigation(NavigationIntent.ToggleBookmark) |
          CommandIntent.Comments(CommentsIntent.AddDocumentComment(_) | CommentsIntent.DeleteDocumentComment) =>
        true
      case _ => false

  /** The cursor of the pane the menu was opened on at `clicked`, unless that is on what is selected there. */
  private def cursorTaken(state: AppState, target: Focus, clicked: CursorPosition): AppState =
    val moved = for
      paneId <- target match
        case Focus.EditorPane(paneId) => Some(paneId)
        case _                        => None
      bufferId <- state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId)
      buffer   <- state.persisted.buffers.get(bufferId)
      if !EditorMenu.isOnSelection(buffer, clicked)
    yield
      val there = buffer.copy(editing = EditingState.fromCursors(List(Cursor(clicked))))
      state.copy(persisted =
        state.persisted.copy(
          buffers = state.persisted.buffers.updated(bufferId, there),
          layout = state.persisted.layout.copy(activeEditorPaneId = Some(paneId))
        )
      )
    moved.getOrElse(state)

  def command(item: ContextMenuItem): Option[Command] =
    item.action match
      case ContextMenuAction.Run(command) => Some(command)
      case _                              => None

  /** The enabled item whose underlined letter is `char`, in either case. */
  def lettered(menu: ContextMenu, char: Char): Option[ContextMenuItem] =
    menu.items.find(item => item.enabled && item.mnemonic.flatMap(item.label.lift).exists(_.toLower == char.toLower))

  /** The enabled item nearest `from` going `step` (1 or -1), wrapping, or `from` itself when none is. */
  def nearestEnabled(menu: ContextMenu, from: Int, step: Int): Int =
    val count = menu.items.size
    (0 until count).iterator
      .map(offset => Math.floorMod(from + step * offset, count))
      .find(index => menu.items.lift(index).exists(_.enabled))
      .getOrElse(from)
