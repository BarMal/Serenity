package com.serenity.state.components

import com.serenity.command.Command
import com.serenity.state.core.EditorState
import com.serenity.state.models.{AppState, ContextMenu, ContextMenuAction, ContextMenuItem}

/** What choosing an item of a menu does, from the keyboard or the pointer alike. */
object ContextMenuChoice:

  /** The menu closed, focus back where it was before the menu opened, and a chosen document brought forward. */
  def closedOn(menu: ContextMenu, item: ContextMenuItem)(state: AppState): AppState =
    val closed    = state.withoutContextMenu
    val refocused = closed.copy(persisted = closed.persisted.copy(focus = menu.targetFocus))
    item.action match
      case ContextMenuAction.SwitchTo(bufferId) if refocused.persisted.buffers.contains(bufferId) =>
        EditorState.switchToBuffer(refocused, bufferId)
      case _ => refocused

  def command(item: ContextMenuItem): Option[Command] =
    item.action match
      case ContextMenuAction.Run(command) => Some(command)
      case _                              => None

  /** The enabled item nearest `from` going `step` (1 or -1), wrapping, or `from` itself when none is. */
  /** The enabled item whose underlined letter is `char`, in either case. */
  def lettered(menu: ContextMenu, char: Char): Option[ContextMenuItem] =
    menu.items.find(item => item.enabled && item.mnemonic.flatMap(item.label.lift).exists(_.toLower == char.toLower))

  def nearestEnabled(menu: ContextMenu, from: Int, step: Int): Int =
    val count = menu.items.size
    (0 until count).iterator
      .map(offset => Math.floorMod(from + step * offset, count))
      .find(index => menu.items.lift(index).exists(_.enabled))
      .getOrElse(from)
