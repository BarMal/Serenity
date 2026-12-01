# Notice strip build, screenshots (#2570 item 9, draft PR #2828)

Images only. Rendered through the real Skia renderer (120x34 cells, device scale 2).

- `img/corner-{dark,light}-*.png`: BEFORE, the corner rectangle as on the head of #2828 before the strip.
- `img/strip-{bottom,top}-{dark,light}-*.png`: AFTER, the notice strip.

Scenes: `a-info`, `b-warning`, `b-error`, `c-question` (unfocused), `d-question-focused`, `e-two-notices` (shows `+1 more`),
`f-long-message`, `g-status-line-info` and `g-status-line-question` (status line on: the info overlays above it, the
question pushes it up). The corner scenes have no top or bottom variant.

Regenerate: `NOTICE_SCREENSHOTS_DIR=<dir> sbt "app/testOnly com.serenity.NoticeStripScreenshotSpec"`.
`h-tint-{info,warning,error}-{off,subtle,strong,bar,subtle-bar}` (bottom only): the owner's tint addition. `subtle` and
`strong` are `notices.tint`; `bar` is `notices.accent_bar = true` with no tint; `subtle-bar` is both. All the `strip-*`
frames use the defaults (`subtle`, accent bar on) and the one layout grid (level column, message, choices under the message,
hint and `+N more` at the right edge).

Not shown: the TUI (covered by `TerminalNoticeStripSpec` and `NoticeStripGridSpec`, which assert the text layout).

After the owner's review of the first sheets: the default look is `subtle` plus the accent bar; Info has a blue of its own
(`ui.info` in the theme); the key hint and `+N more` sit on the message row at the right edge (own row only when the
message leaves no room); the focused hint is right-aligned like the others; the label is the level's colour with no box
for every level.
