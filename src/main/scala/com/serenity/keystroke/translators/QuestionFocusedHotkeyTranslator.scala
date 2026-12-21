package com.serenity.keystroke.translators

import com.serenity.keystroke.events.{Event, Quit, RunCommand, ToggleCommandRunner, ToggleShortcutsHelp}

/** The global chords that still work while a question notice has focus. Undo, redo and every other global event reach
  * the editor without passing through the focused component, so the only place to stop them is here: a chord not on
  * this list is dropped, and a hotkey added later is dropped until someone decides it is not about the editor.
  */
class QuestionFocusedHotkeyTranslator(global: GlobalHotkeyTranslator) extends Translator[Event]:

  override lazy val converters = global.converters.map(converter => Function.unlift(converter.lift(_).filter(kept)))

  private def kept(event: Event): Boolean =
    event match
      case ToggleCommandRunner | Quit | ToggleShortcutsHelp => true
      case RunCommand(id)                                   => id == "focus-notice"
      case _                                                => false
