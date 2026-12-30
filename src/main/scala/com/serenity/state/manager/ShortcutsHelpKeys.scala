package com.serenity.state.manager

import com.serenity.keystroke.events.*
import com.serenity.state.models.*
import com.serenity.ui.layout.{LayoutRect, ListPanelScrolling}

/** The keys the open shortcuts help takes from the document. It never holds focus, so every other key still types. */
private[manager] object ShortcutsHelpKeys:

  /** `state` with the help scrolled by `event`; `None` when the key is not the help's. A focused surface, such as the
    * command palette over the help, keeps its own keys.
    */
  def scrolled(event: Event, state: AppState, authoritativeScene: AuthoritativeUiScene): Option[AppState] =
    for
      _            <- Option.when(isEditorPane(state.persisted.focus))(())
      help         <- state.shortcutsHelpSurface
      viewportSize <- state.runtime.viewportSize
      frameRect    <- authoritativeScene.forState(state, viewportSize).editorContract.overlayRect(help.id)
      lines        <- linesFor(event, help.content, frameRect)
      content      <- ListPanelScrolling.wheeled(help.content, frameRect, lines, state.activeCursorPosition)
    yield PinnedPanelMouseHitTesting.replaceContent(state, help.id, content)

  private def isEditorPane(focus: Focus): Boolean =
    focus match
      case Focus.EditorPane(_) => true
      case _                   => false

  /** The columns of column mode are what the paging keys move by there, so those events are paging keys too. */
  private def linesFor(event: Event, content: SurfaceContent, frameRect: LayoutRect): Option[Int] =
    val page = ListPanelScrolling.viewportRows(content, frameRect)
    event match
      case MoveUp                 => Some(-1)
      case MoveDown               => Some(1)
      case PageUp | ColumnLeft    => Some(-page)
      case PageDown | ColumnRight => Some(page)
      case MoveToStart            => Some(-rowCount(content))
      case MoveToEnd              => Some(rowCount(content))
      case _                      => None

  private def rowCount(content: SurfaceContent): Int =
    content match
      case SurfaceContent.ShortcutsHelp(groups, _) => groups.map(_.rowCount).sum
      case _                                       => 0
