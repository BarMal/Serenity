# Menu bar

Serenity opens with the menu bar hidden, so the window is the text and the cursor; a tap of Alt on its own shows it.
Every command a menu holds is also in the command palette (`Ctrl+P`). Set `ui.menu_bar` in `config.conf`, or pick
Menu Bar under Interface Layout in the palette's settings, to change that. It applies after a restart.

| Value     | What you get                                                                                         |
| --------- | ---------------------------------------------------------------------------------------------------- |
| `hidden`  | No menu bar.                                                                                         |
| `alt`     | No bar until you press and release Alt on its own. This is the default. |
| `visible` | The bar is always shown.                                                                             |

With `alt`, a tap of Alt shows the bar and selects its first menu; Left, Right, Up, Down and Enter work as in any menu.
The bar goes away again when a command from it runs, when you press Escape, when you click elsewhere or when focus
returns to the editor. Tapping Alt again hides it too.

The menu bar exists on Windows and Linux. macOS keeps the application menu the system gives every window and Serenity
adds no menu of its own there, whatever `ui.menu_bar` says.

## Letters

Each menu's title has an underlined letter: Alt with that letter opens the menu. Inside an open menu each item has one
too, typed on its own. A letter your keymap binds under Alt alone is never given to a menu title, so your shortcut keeps
working; change the binding and the menu takes the letter it frees.

`ui.menu_bar_letters` says when the letters are underlined:

| Value    | When                                                                                   |
| -------- | -------------------------------------------------------------------------------------- |
| `on-alt` | While Alt is held, while Alt has shown the bar, and while a menu is open. The default. |
| `always` | Whenever the bar shows.                                                                |

## Submenus

Open Recent, Open Recent Folder and Session open beside their row, marked with an arrow. Right or Enter opens one, Left
or Escape closes it, and the pointer resting on its row opens it too.

On Linux, the SDL window Serenity opens by default draws this bar itself, letters and submenus included. The Swing window
(`--window-host=swing`) uses Swing's menu bar, which has the same menus.

An unrecognised value is reported as an invalid entry when the config loads and the default (`alt`) is used.
