package com.serenity.state.models

import com.serenity.config.{AppConfig, EditorKeyAction, HotkeyAction, HotkeyConfig, HotkeyPurpose, HotkeyTrigger, shown}

/** Builds the toggleable keyboard-shortcuts reference (issue #1247) from the app's actual, currently-configured
  * bindings -- never a hardcoded list, so it cannot drift from what a user has customized via `HotkeyConfig` /
  * `FocusedKeymapConfig`.
  *
  * Scoped to what a user reaches for while actually editing, in sections by purpose: the global hotkeys (save, undo,
  * find, tab management, ...) and the editor's own movement/selection/editing keymap. The command runner, modal, panel
  * and peek keymap groups are deliberately left out of this first version -- each of those surfaces already shows its
  * own current-state hint via the `commandRunnerShowKeyHints` mechanism (issue #931, Stage 3) while it is open, so
  * duplicating them here would mostly repeat what is already on screen at the moment they matter.
  */
object ShortcutsHelpContent:

  def build(config: AppConfig): List[ShortcutHelpGroup] =
    val global = HotkeyPurpose.values.toList.map(purpose =>
      ShortcutHelpGroup(purpose.label, globalEntries(purpose, config.inputConfig.hotkeyConfig))
    )
    val editor = EditorSection.values.toList.map(section =>
      ShortcutHelpGroup(section.title, editorEntries(section, config.inputConfig.focusedKeymapConfig.editor.bindings))
    )
    (global ++ editor).filter(_.entries.nonEmpty)

  private enum EditorSection(val title: String):
    case Caret     extends EditorSection("Moving the Caret")
    case Selection extends EditorSection("Selecting Text")
    case Typing    extends EditorSection("Typing and Deleting")
    case Searching extends EditorSection("Searching")

  private def sectionOf(action: EditorKeyAction): EditorSection =
    import EditorKeyAction.*
    action match
      case MoveLeft | MoveRight | MoveUp | MoveDown | MoveWordLeft | MoveWordRight | MoveSubWordLeft |
          MoveSubWordRight | MoveToStart | MoveToEnd | MoveToStartOfFile | MoveToEndOfFile | PageUp | PageDown =>
        EditorSection.Caret
      case ExtendSelectionLeft | ExtendSelectionRight | ExtendSelectionUp | ExtendSelectionDown |
          ExtendSelectionWordLeft | ExtendSelectionWordRight | ExtendSelectionSubWordLeft |
          ExtendSelectionSubWordRight | ExtendSelectionToLineStart | ExtendSelectionToLineEnd | ExtendSelectionPageUp |
          ExtendSelectionPageDown | ExtendSelectionToStartOfFile | ExtendSelectionToEndOfFile =>
        EditorSection.Selection
      case DeleteBackward | DeleteForward | DeleteWordBackward | DeleteWordForward | DeleteToLineStart |
          DeleteToLineEnd | NewLine | Tab | ReverseTab | Escape =>
        EditorSection.Typing
      case FindNext | FindPrevious => EditorSection.Searching

  private def globalEntries(purpose: HotkeyPurpose, hotkeyConfig: HotkeyConfig): List[ShortcutHelpEntry] =
    HotkeyAction.values.toList
      .filter(_.purpose == purpose)
      .flatMap(action => entryFor(action.configKey, hotkeyConfig.bindingsFor(action)))

  private def editorEntries(
    section: EditorSection,
    bindings: Map[EditorKeyAction, List[HotkeyTrigger]]
  ): List[ShortcutHelpEntry] =
    EditorKeyAction.values.toList
      .filter(sectionOf(_) == section)
      .flatMap(action => entryFor(action.configKey, bindings.getOrElse(action, Nil)))

  private def entryFor(configKey: String, triggers: List[HotkeyTrigger]): Option[ShortcutHelpEntry] =
    Option.when(triggers.nonEmpty)(ShortcutHelpEntry(displayLabel(configKey), triggers.map(_.shown).mkString(" / ")))

  private def displayLabel(configKey: String): String =
    configKey.split("_").filter(_.nonEmpty).map(_.capitalize).mkString(" ")
