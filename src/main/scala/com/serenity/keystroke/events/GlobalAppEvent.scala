package com.serenity.keystroke.events

import java.nio.file.Path

import com.serenity.config.ChromeElement
import com.serenity.keystroke.Modifier
import com.serenity.state.models.{BufferId, PanelId}

/** Handled by `AppEventReducer`. Deliberately not editor events: routing is decided by this parent, never by case order
  * in a match.
  */
sealed trait GlobalAppEvent

case object Quit                    extends GlobalAppEvent
case object ToggleCommandRunner     extends GlobalAppEvent
case object ToggleContextualToolbar extends GlobalAppEvent
case object ToggleShortcutsHelp     extends GlobalAppEvent // F1 (issue #1247)
case object ToggleTabList           extends GlobalAppEvent // issue #1307
case object ToggleChapterGhosts     extends GlobalAppEvent // Ctrl+Shift+G
case object OpenChapterNote         extends GlobalAppEvent // Ctrl+Shift+N
case object OpenKeywordNote         extends GlobalAppEvent // Ctrl+Shift+K
case object ToggleNotesPin          extends GlobalAppEvent // Ctrl+Shift+L
case object ToggleRecentFilesInMode extends GlobalAppEvent // issue #1307

/** A settings preview was put back because the command runner went away without committing it. */
case object SettingsPreviewAbandoned extends GlobalAppEvent

/** Toggles a registered panel's floating (command-palette) presentation open or closed (issue #1310) -- the parametric
  * counterpart to `ToggleTabList`/`ToggleRecentFilesInMode` above, driven by `PanelRegistry` instead of a new case per
  * panel.
  */
final case class TogglePanel(id: PanelId) extends GlobalAppEvent
case object NewTab                        extends GlobalAppEvent // Ctrl+T
case object CloseTab                      extends GlobalAppEvent // Ctrl+W
case object SplitPaneHorizontal           extends GlobalAppEvent // Ctrl+D
case object SplitPaneVertical             extends GlobalAppEvent // Ctrl+Shift+D
case object ClosePane                     extends GlobalAppEvent // Ctrl+Shift+W
case object NextTab                       extends GlobalAppEvent // Ctrl+Tab
case object PreviousTab                   extends GlobalAppEvent // Ctrl+Shift+Tab
case object MoveTabLeft                   extends GlobalAppEvent // Ctrl+Shift+PageUp (issue #1610)
case object MoveTabRight                  extends GlobalAppEvent // Ctrl+Shift+PageDown (issue #1610)
case object FileSearch                    extends GlobalAppEvent // Ctrl+Shift+F
case object GoToFile                      extends GlobalAppEvent // Ctrl+E

/** Runs the registry command with this id (`Command.name`), as choosing it in the palette would: a global key bound to
  * a command rather than to a `HotkeyAction` (issue #1922).
  */
final case class RunCommand(commandId: String) extends GlobalAppEvent

/** Brings a buffer forward from the Window menu, as a tab-bar click does. */
final case class ActivateBuffer(bufferId: BufferId) extends GlobalAppEvent

/** Opens a file chosen from the Open Recent menu, as choosing it on the start page does. */
final case class OpenRecentPath(path: Path) extends GlobalAppEvent

/** Opens a folder chosen from the Open Recent Folder menu as the project root, as Open Folder does. */
final case class OpenRecentFolder(path: Path) extends GlobalAppEvent

/** Moves focus to the editor pane or docked panel next to the focused one on screen (Alt+Arrow by default). */
final case class FocusInDirection(direction: Direction) extends GlobalAppEvent

/** Close-by-id (issue #1078): a tab-bar close-affordance click closing a specific tab, whether or not it is focused --
  * `CloseTab`'s mouse counterpart, sharing `EditorState.closeBuffer` with it rather than requiring a focus switch
  * first.
  */
final case class CloseTabById(bufferId: BufferId) extends GlobalAppEvent

/** Raw bare-modifier press/release, emitted by `SwingInputHandler` for every modifier key while the cursor-peek
  * prototype's `commandRunnerCursorPeekEnabled` flag is on (#1845); `AppEventReducer` decides what they do. Entirely
  * independent of `SwingInputHandler`'s existing `pendingModifierTap` (`ctrl+ctrl`-style hotkey) tracking, which these
  * do not affect.
  */
final case class CursorPeekModifierPressed(modifier: Modifier, atMillis: Long)  extends GlobalAppEvent
final case class CursorPeekModifierReleased(modifier: Modifier, atMillis: Long) extends GlobalAppEvent

/** Emitted alongside every non-modifier key press while cursor peek is on, matching
  * `ModifierTapDetector.otherKeyPressed`'s existing cancellation trigger point in `SwingInputHandler.translatePressed`;
  * cancels a pending cursor-peek gesture the same way a real key already cancels the existing bare-modifier hotkey tap.
  */
case object CursorPeekOtherKeyPressed extends GlobalAppEvent

/** The summon chord of `element` went down: the element is shown for as long as the chord is held, or, if it was
  * locked, dismissed. Sent by the window, which sees keys come and go; see `SummonChordTracker`.
  */
final case class ChromeSummonPressed(element: ChromeElement) extends GlobalAppEvent

/** The summon chord of `element` was let go. */
final case class ChromeSummonReleased(element: ChromeElement) extends GlobalAppEvent

/** Alt was pressed and released on its own: it opens the menu bar's first menu, or closes the open one. */
case object MenuBarAltTapped extends GlobalAppEvent

/** The window leaves its menu bar to the application, which draws one as `ui.menu_bar` says. */
case object MenuBarDrawnInApp extends GlobalAppEvent

/** The window leaves its title bar to the application, which draws one in the menu bar's row. */
case object TitleBarDrawnInApp extends GlobalAppEvent

/** The window was maximised (`maximized`) or restored, as the window system says. */
final case class WindowMaximized(maximized: Boolean) extends GlobalAppEvent

/** Alt went down on its own (`held`) or came up, for the menu bar's underlined letters. */
final case class MenuBarAltHeld(held: Boolean) extends GlobalAppEvent

/** The lock key went down while a summon chord was held: every element held stays shown after release. */
case object ChromeSummonLocked extends GlobalAppEvent

/** The summon chord of `element` pressed in a terminal, which cannot report a key released: it shows and locks the
  * element, and dismisses it the next time.
  */
final case class ChromeSummonToggled(element: ChromeElement) extends GlobalAppEvent
