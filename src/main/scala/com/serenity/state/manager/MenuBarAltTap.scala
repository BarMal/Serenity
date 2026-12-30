package com.serenity.state.manager

import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import com.serenity.state.components.MenuBarDropdown
import com.serenity.state.models.{AppState, MenuBarState}

/** A tap of Alt on its own, as menu bars everywhere take it: the first menu opens with the keyboard in it, and the next
  * tap closes it. A bar shown only for Alt shows while its menu is open.
  */
private[serenity] object MenuBarAltTap:

  def tapped(state: AppState, menuFor: MenuBarMouseHitTesting.MenuFor): AppState =
    val bar = state.runtime.menuBar
    if bar.open.isDefined then state.withoutContextMenu
    else if bar.presence == MenuBarState.Presence.Absent || bar.titles.isEmpty then state
    else openedAt(state, 0, menuFor).getOrElse(state)

  /** The menu `key` opens, if it is Alt alone and the letter of a title; only letters the live keymap leaves free under
    * Alt are any title's, so a key it binds never gets here.
    */
  def lettered(state: AppState, key: KeyStrokeInfo, menuFor: MenuBarMouseHitTesting.MenuFor): Option[AppState] =
    val bar = state.runtime.menuBar
    for
      char <- key.character.filter(_ => key.keyType == InputKey.Character && key.modifiers == Set(Modifier.Alt))
      if bar.presence != MenuBarState.Presence.Absent
      title <- titleLettered(state, char)
      opened <-
        if bar.open.isDefined then Some(MenuBarDropdown.opened(state, title)) else openedAt(state, title, menuFor)
    yield opened

  private def titleLettered(state: AppState, char: Char): Option[Int] =
    val letters = state.runtime.menuBar.letters(state.persisted.config.inputConfig.hotkeyConfig)
    Option(letters.indexWhere(_.exists(_.char.toLower == char.toLower))).filter(_ >= 0)

  private def openedAt(state: AppState, title: Int, menuFor: MenuBarMouseHitTesting.MenuFor): Option[AppState] =
    val revealed = state.copy(runtime = state.runtime.copy(menuBar = state.runtime.menuBar.revealed))
    Some(MenuBarMouseHitTesting.opened(revealed, title, menuFor)).filter(_.runtime.menuBar.open.isDefined)
