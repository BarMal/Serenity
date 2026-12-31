# Context menus: findings and proposal

Left of each image: today. Right: proposed. (6: the proposed menu, then its Go To submenu.) Window 1000 px high, drawn by the app's own renderer. In prose the menu's sideways position is approximate, a limit of the test setup.

| Menu today | Entries | Height |
|---|---|---|
| Novel, no selection or with one | 33 | 629 px |
| Novel, on a misspelled word | 41 | 765 px |
| Code, no selection or with one | 22 | 442 px |

Proposed: 7 to 11 entries, 153 to 221 px. Tabs, explorer, panels and terminal have no context menu today.

## Decisions
1. Short menu by default, the rest in submenus (Format, Go To, More). Recommend yes; setting `ui.context_menu.contents = short | full`, where full is today's list.
2. Hide what cannot apply: Cut and Copy without a selection, alignment in Markdown (it can only fail), Markdown Preview in code, Delete Comment away from a comment, code navigation without a language server. Recommend hiding, not greying.
3. Spelling: three suggestions first, further ones and the two Ignore actions in submenus. Recommend three (today five).
4. New first-level entries: Go to Definition, Find References, Rename and Toggle Line Comment in code; Cut to Darlings with a selection in prose. Recommend yes.
5. Show keyboard shortcuts, as the menu bar does. Recommend yes.
6. Drop the "editor" title and the "1/41" counter. Recommend yes, submenus included.
7. Open with the corner at the pointer, not centred on it. Recommend yes.
8. Never taller than 60% of the window, then scroll. Recommend yes.
9. Menus for tabs and the explorer. Recommend yes, as a second PR after this one.
