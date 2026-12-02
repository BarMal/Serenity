# Notices

A notice tells you something that happened (a file that could not be saved, a language server that stopped) or asks you
a question (a language server offering to import a build). Notices appear on one strip across the top or the bottom of
the window, in the window and in the terminal.

## Where the strip sits

`notices.placement` is `bottom` (the default) or `top` in `config.conf`. The change applies at once.

```
notices.placement = bottom
```

On a window wider than about 120 columns the strip stays 120 columns wide and is centred, because a line of text across
the whole of a very wide window is hard to read.

## Level colours

The strip's background is tinted by its level and a bar in the level's colour runs down its left edge. The colours are
the theme's own: the colours its error and warning text is drawn in, and a blue of its own for info (`ui.info` in a
theme file; a theme that does not name it gets a default blue). A tint is never taken so far that the text stops being
readable. `notices.tint` is `off`, `subtle` (the default) or `strong`; `notices.accent_bar` is `true` (the default) or
`false`.

```
notices.tint = subtle
notices.accent_bar = true
```

Every notice uses one grid: the level in a column at the left (the same style for every level), the message beside it (a
wrapped line continues in the same column), and a question's choices under the message. The key hint and the `+N more`
count sit on the message's own row at the right edge, so a one-line notice is one line tall; they take a row of their
own only when the message leaves no room.

## One strip, a queue behind it

The strip shows one notice, the newest, and a count of the others: `+2 more`. When one goes, the next comes up. A
question is always the one shown first, since it is waiting for you; while a question has focus, that question is the
one shown.

## Questions push the text, the rest overlay it

- A **question** (Info, Warning or Error) takes rows from the window's edge and moves the text and the chrome inward, so
  nothing it is about is hidden while it waits. At the bottom the status line sits above the strip; at the top the tab
  bar sits below it.
- An **info or a warning** overlays the text just inside the tab bar or above the status line, so the page does not
  jump, and leaves by itself after a few seconds. An **error** stays until you dismiss it with `Esc`.

A strip never takes more than half the window.

## Answering a question

A question does not take the keyboard when it appears: you keep typing in the editor. Its choices sit on the strip, side
by side when they fit beside the keys that answer them and on a row of their own when they do not.

| Key or click                 | What it does                                                                |
| ---------------------------- | --------------------------------------------------------------------------- |
| `F6` (Focus Notice Question) | Focuses the question and highlights its first choice; `F6` again leaves focus |
| `Left`, `Right`, `Tab`       | Moves the highlight (while focused)                                         |
| `Enter`                      | Answers with the highlighted choice                                         |
| `Esc`                        | Dismisses the question without answering it (while focused)                 |
| `Up`, `Down`                 | Steps between several questions (while focused)                             |
| A click on a choice          | Answers with that choice at once                                            |
| A click elsewhere on the strip | Focuses the question                                                       |

While a question has focus it is the only thing that receives keys: nothing reaches the editor, and the editing chords
(paste, undo, cut and the rest) do nothing. The command palette, `F6` itself, quit and help still work.
