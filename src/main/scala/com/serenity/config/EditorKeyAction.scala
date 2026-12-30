package com.serenity.config

import com.serenity.keystroke.events.*

enum EditorKeyAction extends KeymapEventAction[EditorEvent]:
  case MoveLeft
  case MoveRight
  case MoveUp
  case MoveDown
  case ExtendSelectionLeft
  case ExtendSelectionRight
  case ExtendSelectionUp
  case ExtendSelectionDown
  case MoveWordLeft
  case MoveWordRight
  case ExtendSelectionWordLeft
  case ExtendSelectionWordRight
  case MoveSubWordLeft
  case MoveSubWordRight
  case ExtendSelectionSubWordLeft
  case ExtendSelectionSubWordRight
  case ExtendSelectionToLineStart
  case ExtendSelectionToLineEnd
  case ExtendSelectionPageUp
  case ExtendSelectionPageDown
  case ExtendSelectionToStartOfFile
  case ExtendSelectionToEndOfFile
  case MoveToStart
  case MoveToEnd
  case MoveToStartOfFile
  case MoveToEndOfFile
  case PageUp
  case PageDown
  case DeleteBackward
  case DeleteForward
  case DeleteWordBackward
  case DeleteWordForward
  case DeleteToLineStart
  case DeleteToLineEnd
  case Escape
  case NewLine
  case Tab
  case ReverseTab
  case FindNext
  case FindPrevious

  def event: EditorEvent =
    this match
      case MoveLeft            => com.serenity.keystroke.events.MoveLeft
      case MoveRight           => com.serenity.keystroke.events.MoveRight
      case MoveUp              => com.serenity.keystroke.events.MoveUp
      case MoveDown            => com.serenity.keystroke.events.MoveDown
      case ExtendSelectionLeft => com.serenity.keystroke.events.ExtendSelectionLeft
      case ExtendSelectionRight =>
        com.serenity.keystroke.events.ExtendSelectionRight
      case ExtendSelectionUp   => com.serenity.keystroke.events.ExtendSelectionUp
      case ExtendSelectionDown => com.serenity.keystroke.events.ExtendSelectionDown
      case MoveWordLeft        => com.serenity.keystroke.events.MoveWordLeft
      case MoveWordRight       => com.serenity.keystroke.events.MoveWordRight
      case ExtendSelectionWordLeft =>
        com.serenity.keystroke.events.ExtendSelectionWordLeft
      case ExtendSelectionWordRight =>
        com.serenity.keystroke.events.ExtendSelectionWordRight
      case MoveSubWordLeft  => com.serenity.keystroke.events.MoveSubWordLeft
      case MoveSubWordRight => com.serenity.keystroke.events.MoveSubWordRight
      case ExtendSelectionSubWordLeft =>
        com.serenity.keystroke.events.ExtendSelectionSubWordLeft
      case ExtendSelectionSubWordRight =>
        com.serenity.keystroke.events.ExtendSelectionSubWordRight
      case ExtendSelectionToLineStart =>
        com.serenity.keystroke.events.ExtendSelectionToLineStart
      case ExtendSelectionToLineEnd =>
        com.serenity.keystroke.events.ExtendSelectionToLineEnd
      case ExtendSelectionPageUp =>
        com.serenity.keystroke.events.ExtendSelectionPageUp
      case ExtendSelectionPageDown =>
        com.serenity.keystroke.events.ExtendSelectionPageDown
      case ExtendSelectionToStartOfFile =>
        com.serenity.keystroke.events.ExtendSelectionToStartOfFile
      case ExtendSelectionToEndOfFile =>
        com.serenity.keystroke.events.ExtendSelectionToEndOfFile
      case MoveToStart        => com.serenity.keystroke.events.MoveToStart
      case MoveToEnd          => com.serenity.keystroke.events.MoveToEnd
      case MoveToStartOfFile  => com.serenity.keystroke.events.MoveToStartOfFile
      case MoveToEndOfFile    => com.serenity.keystroke.events.MoveToEndOfFile
      case PageUp             => com.serenity.keystroke.events.PageUp
      case PageDown           => com.serenity.keystroke.events.PageDown
      case DeleteBackward     => com.serenity.keystroke.events.DeleteBackward
      case DeleteForward      => com.serenity.keystroke.events.DeleteForward
      case DeleteWordBackward => com.serenity.keystroke.events.DeleteWordBackward
      case DeleteWordForward  => com.serenity.keystroke.events.DeleteWordForward
      case DeleteToLineStart  => com.serenity.keystroke.events.DeleteToLineStart
      case DeleteToLineEnd    => com.serenity.keystroke.events.DeleteToLineEnd
      case Escape             => com.serenity.keystroke.events.Escape
      case NewLine            => com.serenity.keystroke.events.NewLine
      case Tab                => com.serenity.keystroke.events.TabKey
      case ReverseTab         => com.serenity.keystroke.events.ReverseTabKey
      case FindNext           => com.serenity.keystroke.events.FindNext
      case FindPrevious       => com.serenity.keystroke.events.FindPrevious

object EditorKeyAction:

  /** The editor's defaults on `osName`. macOS adds its own on top: system-wide there, Option moves by word and Cmd by
    * line and document, with Shift extending the selection. Its directional focus moves off Option+Arrow to match
    * (`GlobalDefaultBindings.directionalFocus`).
    */
  def defaultBindingsFor(osName: String): Map[EditorKeyAction, List[HotkeyTrigger]] =
    if HotkeyConfig.isMac(osName) then
      everyPlatform.map((action, triggers) => action -> (triggers ++ macOnly.getOrElse(action, Nil)))
    else everyPlatform

  private def arrow(key: com.serenity.keystroke.InputKey, modifiers: com.serenity.keystroke.Modifier*): HotkeyTrigger =
    HotkeyTrigger(key, None, modifiers.toSet)

  private val macOnly: Map[EditorKeyAction, List[HotkeyTrigger]] =
    import com.serenity.keystroke.InputKey.{ArrowDown, ArrowLeft, ArrowRight, ArrowUp}
    import com.serenity.keystroke.Modifier.{Alt, Meta, Shift}
    Map(
      EditorKeyAction.MoveWordLeft                 -> List(arrow(ArrowLeft, Alt)),
      EditorKeyAction.MoveWordRight                -> List(arrow(ArrowRight, Alt)),
      EditorKeyAction.ExtendSelectionWordLeft      -> List(arrow(ArrowLeft, Alt, Shift)),
      EditorKeyAction.ExtendSelectionWordRight     -> List(arrow(ArrowRight, Alt, Shift)),
      EditorKeyAction.MoveToStart                  -> List(arrow(ArrowLeft, Meta)),
      EditorKeyAction.MoveToEnd                    -> List(arrow(ArrowRight, Meta)),
      EditorKeyAction.ExtendSelectionToLineStart   -> List(arrow(ArrowLeft, Meta, Shift)),
      EditorKeyAction.ExtendSelectionToLineEnd     -> List(arrow(ArrowRight, Meta, Shift)),
      EditorKeyAction.MoveToStartOfFile            -> List(arrow(ArrowUp, Meta)),
      EditorKeyAction.MoveToEndOfFile              -> List(arrow(ArrowDown, Meta)),
      EditorKeyAction.ExtendSelectionToStartOfFile -> List(arrow(ArrowUp, Meta, Shift)),
      EditorKeyAction.ExtendSelectionToEndOfFile   -> List(arrow(ArrowDown, Meta, Shift))
    )

  private val everyPlatform: Map[EditorKeyAction, List[HotkeyTrigger]] = Map(
    EditorKeyAction.MoveLeft  -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.ArrowLeft, None, Set.empty)),
    EditorKeyAction.MoveRight -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.ArrowRight, None, Set.empty)),
    EditorKeyAction.MoveUp    -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.ArrowUp, None, Set.empty)),
    EditorKeyAction.MoveDown  -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.ArrowDown, None, Set.empty)),
    EditorKeyAction.ExtendSelectionLeft -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowLeft,
        None,
        Set(com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.ExtendSelectionRight -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowRight,
        None,
        Set(com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.ExtendSelectionUp -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowUp,
        None,
        Set(com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.ExtendSelectionDown -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowDown,
        None,
        Set(com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.MoveWordLeft -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowLeft,
        None,
        Set(com.serenity.keystroke.Modifier.Ctrl)
      )
    ),
    EditorKeyAction.MoveWordRight -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowRight,
        None,
        Set(com.serenity.keystroke.Modifier.Ctrl)
      )
    ),
    EditorKeyAction.ExtendSelectionWordLeft -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowLeft,
        None,
        Set(com.serenity.keystroke.Modifier.Ctrl, com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.ExtendSelectionWordRight -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowRight,
        None,
        Set(com.serenity.keystroke.Modifier.Ctrl, com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.MoveSubWordLeft -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowLeft,
        None,
        Set(com.serenity.keystroke.Modifier.Ctrl, com.serenity.keystroke.Modifier.Alt)
      )
    ),
    EditorKeyAction.MoveSubWordRight -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowRight,
        None,
        Set(com.serenity.keystroke.Modifier.Ctrl, com.serenity.keystroke.Modifier.Alt)
      )
    ),
    EditorKeyAction.ExtendSelectionSubWordLeft -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowLeft,
        None,
        Set(
          com.serenity.keystroke.Modifier.Ctrl,
          com.serenity.keystroke.Modifier.Alt,
          com.serenity.keystroke.Modifier.Shift
        )
      )
    ),
    EditorKeyAction.ExtendSelectionSubWordRight -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.ArrowRight,
        None,
        Set(
          com.serenity.keystroke.Modifier.Ctrl,
          com.serenity.keystroke.Modifier.Alt,
          com.serenity.keystroke.Modifier.Shift
        )
      )
    ),
    EditorKeyAction.MoveToStart -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.Home, None, Set.empty)),
    EditorKeyAction.MoveToEnd   -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.End, None, Set.empty)),
    EditorKeyAction.ExtendSelectionToLineStart -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.Home,
        None,
        Set(com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.ExtendSelectionToLineEnd -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.End,
        None,
        Set(com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.MoveToStartOfFile -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.Home, None, Set(com.serenity.keystroke.Modifier.Ctrl))
    ),
    EditorKeyAction.MoveToEndOfFile -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.End, None, Set(com.serenity.keystroke.Modifier.Ctrl))
    ),
    EditorKeyAction.ExtendSelectionToStartOfFile -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.Home,
        None,
        Set(com.serenity.keystroke.Modifier.Ctrl, com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.ExtendSelectionToEndOfFile -> List(
      HotkeyTrigger(
        com.serenity.keystroke.InputKey.End,
        None,
        Set(com.serenity.keystroke.Modifier.Ctrl, com.serenity.keystroke.Modifier.Shift)
      )
    ),
    EditorKeyAction.PageUp   -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.PageUp, None, Set.empty)),
    EditorKeyAction.PageDown -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.PageDown, None, Set.empty)),
    EditorKeyAction.ExtendSelectionPageUp -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.PageUp, None, Set(com.serenity.keystroke.Modifier.Shift))
    ),
    EditorKeyAction.ExtendSelectionPageDown -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.PageDown, None, Set(com.serenity.keystroke.Modifier.Shift))
    ),
    // Shift is bound explicitly rather than stripped: it is often still held after a capital, and Shift+Backspace
    // would otherwise be dropped silently, while every other Shift chord stays distinct.
    EditorKeyAction.DeleteBackward -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.Backspace, None, Set.empty),
      HotkeyTrigger(com.serenity.keystroke.InputKey.Backspace, None, Set(com.serenity.keystroke.Modifier.Shift))
    ),
    EditorKeyAction.DeleteForward -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.Delete, None, Set.empty),
      HotkeyTrigger(com.serenity.keystroke.InputKey.Delete, None, Set(com.serenity.keystroke.Modifier.Shift))
    ),
    EditorKeyAction.DeleteWordBackward -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.Backspace, None, Set(com.serenity.keystroke.Modifier.Ctrl)),
      // Alt+Backspace as the readline-standard alternate: many legacy terminals (e.g. Git Bash/MSYS) collapse
      // Ctrl+Backspace to a plain Backspace (#1320) but do deliver Alt+Backspace as ESC+DEL.
      HotkeyTrigger(com.serenity.keystroke.InputKey.Backspace, None, Set(com.serenity.keystroke.Modifier.Alt))
    ),
    EditorKeyAction.DeleteWordForward -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.Delete, None, Set(com.serenity.keystroke.Modifier.Ctrl)),
      // Option+Delete, the macOS word-forward delete; Alt+Backspace above is its backward twin.
      HotkeyTrigger(com.serenity.keystroke.InputKey.Delete, None, Set(com.serenity.keystroke.Modifier.Alt))
    ),
    // Cmd is Modifier.Meta from the Swing handler. Unconditional rather than per platform: a terminal never reports
    // Meta, and on Windows/Linux nothing else binds Meta+Backspace/Delete, so the triggers are inert there.
    EditorKeyAction.DeleteToLineStart -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.Backspace, None, Set(com.serenity.keystroke.Modifier.Meta))
    ),
    EditorKeyAction.DeleteToLineEnd -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.Delete, None, Set(com.serenity.keystroke.Modifier.Meta))
    ),
    EditorKeyAction.Escape     -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.Escape, None, Set.empty)),
    EditorKeyAction.NewLine    -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.Enter, None, Set.empty)),
    EditorKeyAction.Tab        -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.Tab, None, Set.empty)),
    EditorKeyAction.ReverseTab -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.ReverseTab, None, Set.empty)),
    EditorKeyAction.FindNext   -> List(HotkeyTrigger(com.serenity.keystroke.InputKey.F3, None, Set.empty)),
    EditorKeyAction.FindPrevious -> List(
      HotkeyTrigger(com.serenity.keystroke.InputKey.F3, None, Set(com.serenity.keystroke.Modifier.Shift))
    )
  )

  // Declared after the maps it reads: a val initialised before them would read them as null.
  val defaultBindings: Map[EditorKeyAction, List[HotkeyTrigger]] = defaultBindingsFor(HotkeyOverrides.runningOs)

  given KeymapActionCodec[EditorKeyAction] with
    def values: List[EditorKeyAction]                              = EditorKeyAction.values.toList
    def defaultBindings: Map[EditorKeyAction, List[HotkeyTrigger]] = EditorKeyAction.defaultBindings
