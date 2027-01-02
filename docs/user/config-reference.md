<!-- Generated from ConfigFileFormat by WriteConfigDocs; edit the descriptions there, not here. -->
# Settings reference

Every setting `config.conf` can hold, with its default and what it does. Serenity writes the file itself and keeps
a comment above each setting saying the same as this page. A setting you leave out keeps its default.

| Key | Default | Description |
|---|---|---|
| `config.version` | `7` | The format version of this file; Serenity writes it and upgrades older files |

Workspace

| Key | Default | Description |
|---|---|---|
| `workspace.mode` | `code` | code or prose. Filters which settings are shown, and gates code-only tooling: language servers and project build, run, test and debug |
| `workspace.show_all_settings` | `false` | Show every setting, whatever workspace.mode filters out |
| `workspace.minimum_pane_width` | `50` | The narrowest a pane's text may be, in cells, before its gutters and line numbers are added; a dock stops growing when the panes beside it are down to this |

| Key | Default | Description |
|---|---|---|
| `startup.on_launch` | `start-page` | What Serenity opens to when it starts without a file: start-page, or last-session to open the last session directly (the start page, saying why, when there is none) |

| Key | Default | Description |
|---|---|---|
| `files.auto_save` | `off` | Write a file's unsaved changes to the file itself: off, after-delay, on-focus-change (switching buffers or leaving the window) or on-window-change (leaving the window) |
| `files.auto_save_delay_ms` | `1000` | Milliseconds after the last edit that after-delay waits before saving (at least 100) |

Editor: what the text area shows

| Key | Default | Description |
|---|---|---|
| `editor.syntax_highlighting` | `false` | Colour code by its syntax |
| `editor.unhighlighted_code` | `plain` | Code no language server colours: plain, or muted (grey italic) |
| `editor.smart_punctuation` | `false` | In prose, turn straight quotes, double hyphens and three periods into curly quotes, dashes and an ellipsis as you type |

Large files: a file above warn_above_chars opens with a warning; above tooling_off_above_chars (while optimizations is on) it also goes without language servers and spell check

| Key | Default | Description |
|---|---|---|
| `editor.large_file.optimizations` | `true` | Turn language servers and spell check off for files above tooling_off_above_chars |
| `editor.large_file.warn_above_chars` | `5000000` | Size, in characters, above which a file opens with a warning |
| `editor.large_file.tooling_off_above_chars` | `20000000` | Size, in characters, above which a file opens without language servers and spell check |
| `editor.tab_size` | `4` | Width of a tab, in cells |
| `editor.insert_spaces` | `true` | Whether Tab inserts spaces (true) or a tab character (false) |
| `editor.word_wrap` | `true` | Wrap long lines at the wrap column instead of scrolling sideways |
| `editor.scrollbar` | `false` | A scrollbar in each editor pane: a thin overlay in the window, the last column in a terminal |
| `editor.tab_strip` | `off` | The tab strip: auto shows it once two or more files are open, off never does |
| `editor.tab_max_width` | `28` | The widest a tab in the tab strip may be, in cells (8 to 60; a value outside the range is clamped and reported) |
| `editor.visual_line_navigation` | `true` | Up and Down move the cursor by wrapped rows on screen rather than by lines |
| `editor.find.live_search` | `true` | Find as you type: matches are looked for while the query is typed and the view follows the nearest; off, find searches when Enter is pressed |
| `editor.find.settle_delay_ms` | `250` | Milliseconds typing in find must pause before every match is highlighted |
| `editor.typewriter_scrolling` | `false` | Keep the cursor's line vertically centred (typewriter scrolling), padding past the document's end |
| `editor.cursor.offscreen_surfaces` | `reveal-cursor` | A popup opened with the cursor scrolled out of view: reveal-cursor scrolls back to it, summon-cursor moves it to the middle of the view, clamp leaves both and pins the popup to the view's edge |
| `notices.placement` | `bottom` | Where notices appear: a strip across the top or the bottom of the window. A question pushes the text aside and waits for an answer; an info or warning overlays the text and leaves by itself |
| `notices.tint` | `subtle` | How strongly the notice strip is tinted by its level, from the theme's own colours: off, subtle or strong |
| `notices.accent_bar` | `true` | A bar in the notice level's colour down the notice strip's left edge |
| `ui.context_menu.contents` | `short` | What the editor's context menu lists: short (the rest in submenus) or full (everything at once) |
| `ui.context_menu.dividers` | `true` | A thin line between the groups of the context menu; a terminal shows none |
| `editor.wrap_column` | `edge` | Where a line wraps inside the text area, in every mode: edge, a count of cells (80) or of the prose font's ch (66ch). With auto gutters a set column is centred. In column mode it is one column's width |

Column mode: an e-reader-style layout of as many columns as fit the wrap column plus the gap between them. Only takes effect while word wrap is also on

| Key | Default | Description |
|---|---|---|
| `editor.column_mode` | `false` | Lay prose out in columns; code never is |
| `editor.column_gap` | `2` | Cells between two columns |
| `editor.column_count` | `auto` | How many columns: auto fits as many as the width allows, or a number |
| `editor.line_numbers` | `false` | Show line numbers |
| `editor.line_number_side` | `left` | Which side line numbers go on: left, right or both |
| `editor.line_number_divider` | `none` | What stands between line numbers and the text: none, hairline or stripe |
| `editor.line_number_margin_left` | `auto` | Cells between the panel's left edge and the line numbers |
| `editor.line_number_margin_right` | `0` | Cells between the panel's right edge and the line numbers |
| `editor.line_number_padding` | `auto` | Cells between the line numbers and the text |
| `editor.comments` | `floating` | Where document comments are shown: floating, margin or off |
| `editor.pane_headers` | `false` | Show a header with the file's name above each editor pane |
| `editor.focused_text_body` | `false` | Dim every paragraph but the one the cursor is in |
| `editor.contextual_toolbar` | `true` | Show a toolbar of formatting controls for the current document |
| `editor.contextual_toolbar_mode` | `icon-and-text` | How the toolbar's controls are shown: icon-only, text-only or icon-and-text |
| `editor.wheel_scroll_lines` | `3` | Lines one mouse-wheel notch scrolls |
| `editor.clipboard.primary_selection` | `true` | On Linux, selecting text copies it to the primary selection and a middle click pastes it there |
| `explorer.open_mode` | `single-click` | Opening a file from the explorer: double-click, single-click, or preview (a single click opens a temporary tab the next one replaces) |
| `editor.cursor.mode` | `blink` | Whether the cursor blinks or stays steady |
| `editor.cursor.active_color` | `""` | Cursor colour in the focused pane, as #RRGGBB; empty uses the theme's |
| `editor.cursor.inactive_color` | `""` | Cursor colour in other panes, as #RRGGBB; empty uses the theme's |
| `editor.cursor.blink_timeout_ms` | `10000` | Milliseconds the cursor blinks without input before it holds solid; 0 blinks for as long as it is focused. Window only: in a terminal the terminal blinks its own cursor |
| `editor.markdown_view` | `source` | How Markdown is shown: source, split-preview, live-preview or read |
| `document.markdown_live_in_terminal` | `false` | In a terminal, live preview also hides Markdown markers off the cursor's line |
| `editor.default_document_mode` | `plain-text` | Mode for new buffers: plain-text, markdown or rich-text |
| `document.word_goal` | `auto` | Word-count goal for the active document; auto means no goal is set |
| `document.words_today` | `net` | How words written today are counted: net (cuts subtract) or added |
| `document.day_start` | `midnight` | When a writing day starts: midnight, or idle (after day_start_idle_hours away) |
| `document.day_start_idle_hours` | `4` | Hours away after which a new writing day starts, when day_start is idle |
| `document.comment_author` | `auto` | Name new comments and replies are written under; auto uses the operating system's user name |
| `document.drop_caps_enabled` | `true` | Render a drop-cap paragraph's first character as a large glyph several lines tall |
| `document.drop_cap_gap` | `0.25` | Room between the ink of a drop cap's glyph and the text beside it, in em of the body font (0-2) |
| `document.drop_cap_colour` | `accent` | Drop cap colour: text, heading (what headings.colour gives a level 1 heading), accent or #RRGGBB |
| `document.chapter_ghosts` | `true` | Show a chapter note's overview, faded, under an empty chapter when a session starts |
| `document.analysis_debounce_ms` | `150` | Milliseconds edits must pause before spell check analyses the document again |
| `document.outline_debounce_ms` | `150` | Milliseconds edits must pause before the outline is parsed again |

Text area insets from the edges of the central workspace

| Key | Default | Description |
|---|---|---|
| `editor.text_area.left` | `2cells` | Inset from the workspace's left edge: a share of its width (N or N%), Ncells, Nch or auto |
| `editor.text_area.right` | `2cells` | Inset from the workspace's right edge: a share of its width (N or N%), Ncells, Nch or auto |
| `editor.text_area.top` | `0.0` | Inset from the workspace's top edge: a share of its height (N or N%) or Ncells rows |
| `editor.text_area.bottom` | `0.0` | Inset from the workspace's bottom edge: a share of its height (N or N%) or Ncells rows |

Status line. Colour and alpha overrides left empty or auto use the active theme's panel colours

| Key | Default | Description |
|---|---|---|
| `status.segments` | `"position, language, title, mode"` | What the status line shows, as comma-separated segments (position, title, language, mode, word_count, char_count, reading_time), or off |
| `status.placement` | `off` | pinned (a row under the workspace), floating (a quiet row that follows the cursor) or off |
| `status.foreground_color` | `""` | Status line text colour, as #RRGGBB |
| `status.background_color` | `""` | Status line background colour, as #RRGGBB |
| `status.background_alpha` | `auto` | Status line background opacity, 0.0 to 1.0 |

Typography: the prose font is for documents, the code font for code, the UI font for the interface

| Key | Default | Description |
|---|---|---|
| `typography.prose.family` | `"Noto Sans"` | Prose font family |
| `typography.code.family` | `"Monaspace Neon (Bundled)"` | Code font family |
| `typography.ui.family` | `"Noto Sans"` | UI font family |
| `typography.prose.size` | `12.0` | Prose font size, in points (8-48) |
| `typography.code.size` | `12.0` | Code font size, in points (8-48) |
| `typography.ui.size` | `12.0` | UI font size, in points (8-48) |
| `typography.previous_sizes` | `off` | The prose, code and UI sizes from before the last size change, for Undo Last Size Change, or off |
| `typography.prose.ligatures` | `true` | Join character pairs the prose font has ligatures for |
| `typography.code.ligatures` | `true` | Join character pairs the code font has ligatures for |
| `typography.ui.ligatures` | `false` | Join character pairs the UI font has ligatures for |
| `typography.fallback.families` | `[]` | Fonts tried, in order, for characters the code, prose or UI font has no glyph for (CJK, Arabic, symbols); the system's own fonts follow. Family names, e.g. ["Noto Sans CJK JP"] |
| `typography.scale.mode` | `auto` | How all text adapts to the display: auto or manual (uses scale.factor) |
| `typography.scale.factor` | `1.0` | The text scale manual mode uses (0.5-4.0); under auto it is reset to 1.0 |

Export and print typography, separate from the screen; auto takes the preset's value

| Key | Default | Description |
|---|---|---|
| `export.typography.preset` | `smf-courier` | The manuscript format exports start from: smf-courier |
| `export.typography.paper` | `letter` | Paper size: letter or a4 |
| `export.typography.font_size` | `auto` | Font size, in points |
| `export.typography.line_spacing` | `auto` | Line spacing, as a multiple of the font size |
| `export.typography.margin` | `auto` | Page margin, in points |
| `export.typography.first_line_indent` | `auto` | Indent of a paragraph's first line, in points |

Headings: every setting is auto (the default look) unless set. Bold, italic, underline and rule take auto, true or false; align takes auto, left, centre, right or justify; colour takes auto (follow headings.colour), text, heading (the theme's heading colour), accent, secondary, muted or #RRGGBB. A paragraph's own alignment still wins. No space is added above the first line of a document or a page. A terminal has no sizes and rounds space to whole rows, so auto there climbs a ladder: level 1 bold and underlined, 2 bold, 3 bold italic, and levels 4 to 6 bold in the accent, string and muted colours; set a key to take a level off it. A rule in a terminal is a line of box-drawing cells in the row below the heading, which space_after auto reserves

| Key | Default | Description |
|---|---|---|
| `headings.h1.size` | `auto` | Size of a level 1 heading, as a multiple of the body size (1-8) |
| `headings.h1.bold` | `auto` | Whether a level 1 heading is bold |
| `headings.h1.italic` | `auto` | Whether a level 1 heading is italic |
| `headings.h1.family` | `auto` | Font family of a level 1 heading; auto uses the body's font |
| `headings.h1.colour` | `auto` | Colour of a level 1 heading |
| `headings.h1.align` | `auto` | Alignment of a level 1 heading |
| `headings.h1.space_before` | `auto` | Room above a level 1 heading, in em of its own size (0-8) |
| `headings.h1.space_after` | `auto` | Room below a level 1 heading, in em of its own size (0-8) |
| `headings.h1.underline` | `auto` | Whether a level 1 heading is underlined |
| `headings.h1.rule` | `auto` | Whether a line is drawn under a level 1 heading |
| `headings.h2.size` | `auto` | Size of a level 2 heading, as a multiple of the body size (1-8) |
| `headings.h2.bold` | `auto` | Whether a level 2 heading is bold |
| `headings.h2.italic` | `auto` | Whether a level 2 heading is italic |
| `headings.h2.family` | `auto` | Font family of a level 2 heading; auto uses the body's font |
| `headings.h2.colour` | `auto` | Colour of a level 2 heading |
| `headings.h2.align` | `auto` | Alignment of a level 2 heading |
| `headings.h2.space_before` | `auto` | Room above a level 2 heading, in em of its own size (0-8) |
| `headings.h2.space_after` | `auto` | Room below a level 2 heading, in em of its own size (0-8) |
| `headings.h2.underline` | `auto` | Whether a level 2 heading is underlined |
| `headings.h2.rule` | `auto` | Whether a line is drawn under a level 2 heading |
| `headings.h3.size` | `auto` | Size of a level 3 heading, as a multiple of the body size (1-8) |
| `headings.h3.bold` | `auto` | Whether a level 3 heading is bold |
| `headings.h3.italic` | `auto` | Whether a level 3 heading is italic |
| `headings.h3.family` | `auto` | Font family of a level 3 heading; auto uses the body's font |
| `headings.h3.colour` | `auto` | Colour of a level 3 heading |
| `headings.h3.align` | `auto` | Alignment of a level 3 heading |
| `headings.h3.space_before` | `auto` | Room above a level 3 heading, in em of its own size (0-8) |
| `headings.h3.space_after` | `auto` | Room below a level 3 heading, in em of its own size (0-8) |
| `headings.h3.underline` | `auto` | Whether a level 3 heading is underlined |
| `headings.h3.rule` | `auto` | Whether a line is drawn under a level 3 heading |
| `headings.h4.size` | `auto` | Size of a level 4 heading, as a multiple of the body size (1-8) |
| `headings.h4.bold` | `auto` | Whether a level 4 heading is bold |
| `headings.h4.italic` | `auto` | Whether a level 4 heading is italic |
| `headings.h4.family` | `auto` | Font family of a level 4 heading; auto uses the body's font |
| `headings.h4.colour` | `auto` | Colour of a level 4 heading |
| `headings.h4.align` | `auto` | Alignment of a level 4 heading |
| `headings.h4.space_before` | `auto` | Room above a level 4 heading, in em of its own size (0-8) |
| `headings.h4.space_after` | `auto` | Room below a level 4 heading, in em of its own size (0-8) |
| `headings.h4.underline` | `auto` | Whether a level 4 heading is underlined |
| `headings.h4.rule` | `auto` | Whether a line is drawn under a level 4 heading |
| `headings.h5.size` | `auto` | Size of a level 5 heading, as a multiple of the body size (1-8) |
| `headings.h5.bold` | `auto` | Whether a level 5 heading is bold |
| `headings.h5.italic` | `auto` | Whether a level 5 heading is italic |
| `headings.h5.family` | `auto` | Font family of a level 5 heading; auto uses the body's font |
| `headings.h5.colour` | `auto` | Colour of a level 5 heading |
| `headings.h5.align` | `auto` | Alignment of a level 5 heading |
| `headings.h5.space_before` | `auto` | Room above a level 5 heading, in em of its own size (0-8) |
| `headings.h5.space_after` | `auto` | Room below a level 5 heading, in em of its own size (0-8) |
| `headings.h5.underline` | `auto` | Whether a level 5 heading is underlined |
| `headings.h5.rule` | `auto` | Whether a line is drawn under a level 5 heading |
| `headings.h6.size` | `auto` | Size of a level 6 heading, as a multiple of the body size (1-8) |
| `headings.h6.bold` | `auto` | Whether a level 6 heading is bold |
| `headings.h6.italic` | `auto` | Whether a level 6 heading is italic |
| `headings.h6.family` | `auto` | Font family of a level 6 heading; auto uses the body's font |
| `headings.h6.colour` | `auto` | Colour of a level 6 heading |
| `headings.h6.align` | `auto` | Alignment of a level 6 heading |
| `headings.h6.space_before` | `auto` | Room above a level 6 heading, in em of its own size (0-8) |
| `headings.h6.space_after` | `auto` | Room below a level 6 heading, in em of its own size (0-8) |
| `headings.h6.underline` | `auto` | Whether a level 6 heading is underlined |
| `headings.h6.rule` | `auto` | Whether a line is drawn under a level 6 heading |
| `headings.colour` | `auto` | Colour of every heading: auto (rich-text headings in the text colour, Markdown headings in the heading colour), text, heading, accent, secondary or muted, for both kinds of document |
| `headings.damping` | `true` | Grow heading sizes more slowly above a body of damping_threshold points |
| `headings.damping_threshold` | `24.0` | Body size, in points before any device scale, above which damping starts |

Chapter openings: the first paragraph after each chapter title (and, per scene_break, after a scene break) can be set off. A document can override every one of these

| Key | Default | Description |
|---|---|---|
| `openings.enabled` | `false` | Set off chapter openings |
| `openings.letter` | `drop` | The opening letter: drop, raised or hybrid (a raised letter that sinks hybrid_sink_lines lines) |
| `openings.hybrid_sink_lines` | `2` | Lines a hybrid opening letter sinks (2-6) |
| `openings.small_caps` | `false` | Set an opening's first line in small capitals |
| `openings.epigraph` | `auto` | Which paragraphs count as an epigraph before the opening: auto, never or marker (only paragraphs carrying epigraph_marker) |
| `openings.epigraph_marker` | `epigraph` | The marker that makes a paragraph an epigraph when epigraph is marker |
| `openings.scene_break` | `none` | How the paragraph after a scene break is set off: none, small-caps or full |
| `openings.hand_drop_cap` | `hand` | For an opening that already has a hand-made drop cap: hand, hand-small-caps or opening |

Look

| Key | Default | Description |
|---|---|---|
| `ui.density` | `comfortable` | Interface density: compact, comfortable or spacious |
| `ui.diagnostic_highlight_blend_weight` | `0.45` | How strongly a misspelled-word or diagnostic highlight's severity colour shows through (0.0-1.0) |
| `ui.file_dialog` | `auto` | File dialogs for open and save: auto uses the system dialog unless GTK's schemas are missing (which would crash the app), then Swing's own; native always uses the system dialog; swing never does. Needs a restart |
| `ui.element_gap` | `auto` | Space between interface elements (0-8), or auto to follow the density |
| `ui.outline_thickness` | `2` | Thickness of outlines and borders, in pixels at the default UI font size (1-8); grows and shrinks with the UI font size and text scale |
| `ui.corner_radius` | `12` | Corner radius in pixels at the default UI font size (0 to 32; 0 is square; a value outside the range is clamped and reported); grows and shrinks with the UI font size and text scale |
| `ui.docked_corner_style` | `floating` | Style of docked panels, the status bar and the tab strip: floating insets them by the element gap so every corner rounds; flush keeps them against the window and rounds only the corners facing the workspace |
| `ui.pane_header_corners` | `rounded` | Whether the editor pane header's top corners are rounded or square |
| `ui.panel_title_style` | `bold` | Weight of a docked panel's title: bold or plain |
| `ui.start_page` | `justified` | Start page, in groups under headings: justified puts names at the left and folders and keys at the right, left puts folders beside their names, centred centres every row; list is one centred list of whole paths |
| `ui.pane_header_style` | `quiet` | quiet marks the active pane's header with bold and a line; filled colours it in |
| `ui.list_rows` | `auto` | Palette and settings rows: two-line, one-line, or auto (one-line at Compact) |
| `ui.file_name.pane_header` | `true` | Show the file's name in its pane header; off, the header says only unsaved |
| `ui.file_name.tab` | `true` | Show the file's name on its tab; off, tabs are numbered |
| `ui.file_name.window_title` | `true` | Show the file's name in the window title. The status line shows it when status.segments has title |
| `ui.readout.enabled` | `false` | Show a quiet line after the cursor's line saying where the resting caret is |
| `ui.readout.rest_ms` | `600` | Milliseconds the caret rests before the readout shows |
| `ui.layout` | `minimal` | minimal starts with line numbers, pane headers, the status bar, the tab strip and the scrollbar all off, and a margin at each side of the text; conventional with all of them on and no margin. It only chooses what those start as: any of their own keys (editor.line_numbers, editor.pane_headers, status.placement, editor.tab_strip, editor.scrollbar, editor.text_area.left, editor.text_area.right) set anywhere in this file wins |
| `ui.menu_bar` | `hidden` | Menu bar in the desktop window: hidden (every command stays in the command runner), alt (shown while Alt is tapped on its own) or visible (always shown). Applies after restart |
| `ui.menu_bar_letters` | `on-alt` | Underline menu letters: on-alt (Alt held, bar shown by Alt, menu open) or always |

Summon: hold a chord to show hidden chrome for as long as it is held: the modifiers with the letter of the element. Press the lock key while holding it to keep the element shown; press the chord again to hide it. The terminal cannot see a key released, so there the chord shows and locks, and pressing it again hides

| Key | Default | Description |
|---|---|---|
| `ui.summon.modifiers` | `"alt+shift"` | The modifiers every summon chord holds |
| `ui.summon.lock` | `space` | The key that keeps a summoned element shown |
| `ui.summon.line_numbers` | `l` | The letter that summons line numbers, or off for no chord |
| `ui.summon.status_bar` | `s` | The letter that summons the status bar, or off for no chord |
| `ui.summon.tab_strip` | `t` | The letter that summons the tab strip, or off for no chord |
| `ui.summon.scrollbar` | `b` | The letter that summons the scrollbar, or off for no chord |
| `ui.summon.pane_headers` | `h` | The letter that summons pane headers, or off for no chord |

Where Escape in a focused panel returns focus, per app mode: editor (the active pane) or previous (whatever had focus before the panel)

| Key | Default | Description |
|---|---|---|
| `ui.panel.escape_returns_to.code` | `editor` | Where Escape returns focus in code mode |
| `ui.panel.escape_returns_to.prose` | `editor` | Where Escape returns focus in prose mode |

Command runner; auto follows the interface density and the window height

| Key | Default | Description |
|---|---|---|
| `ui.command_runner.visible_rows` | `auto` | Rows of results the command runner shows |
| `ui.command_runner.item_gap_rows` | `auto` | Blank rows between two results |
| `ui.command_runner.cursor_gap_rows` | `auto` | Rows between the cursor and a command runner opened near it |
| `ui.command_runner.show_key_hints` | `true` | Show each command's key binding beside it |
| `ui.settings.group_previews` | `false` | Preview a selected settings group's contents beneath it, dimmed |
| `ui.palette.result_count` | `true` | Count the palette's results at the end of its query while you type |
| `ui.palette.underline_matches` | `true` | Underline the letters of each palette result that your query matched |
| `ui.palette.section_headings` | `true` | Group the palette's results under a heading for each section |
| `ui.palette.inline_completion` | `false` | Offer to finish the palette's query as the highlighted result, Tab taking it |
| `ui.transitions.level` | `system` | How much moves: system (as the desktop asks), full, reduced (fades only) or off |
| `ui.transitions.panels` | `true` | Fade the palette in and out, on a window drawn by the GPU |
| `ui.transitions.opening_zoom` | `false` | Grow a panel slightly as it fades in |
| `ui.palette.recent_count` | `5` | How many recently run commands an empty palette lists first (0 to 10, 0 for none) |
| `ui.command_runner.cursor_peek.enabled` | `false` | Hold or double-tap a bare modifier to peek the command runner near the cursor |
| `ui.command_runner.cursor_peek.modifier` | `meta` | The modifier that peeks: ctrl, alt, shift or meta |
| `ui.command_runner.cursor_peek.tap_window_ms` | `200` | Milliseconds two taps may be apart to count as a double tap |
| `ui.command_runner.cursor_peek.placement` | `belowcursor` | Where the peek opens: abovecursor or belowcursor |
| `ui.render.fps` | `60` | Frame-rate cap: 30, 60, 90, 120 or uncapped |
| `ui.render.damage_granularity` | `rows` | Damage granularity the renderer honours: rows redraws whole visible lines; cells honours column ranges on monospaced buffers only, falling back to rows for proportional or ligature-shaped text |
| `ui.render.backend` | `auto` | Renderer for the window: auto uses Skia's GPU layer where it loads, falling back to Skia on the CPU if the layer cannot be made; skia or skia-raster (Skia on the CPU, any display) forces one. SERENITY_RENDER_BACKEND overrides this. Needs a restart |
| `ui.render.wayland` | `skia-raster` | On a Wayland session on native Wayland: skia-raster, the default, paints Skia on the CPU; xwayland switches to the X11 toolkit so Skia's GPU layer can run. SERENITY_WAYLAND_RENDER overrides this. Needs a restart |
| `ui.render.skia_vsync` | `false` | Make Skia's GPU layer wait for the display's vertical blank before it presents a frame. Off by default: it adds a few milliseconds of latency, and compositors (Hyprland, GNOME, Windows, macOS) do not tear without it. Turn it on if you see tearing, for example on X11 without a compositor. SKIKO_VSYNC_ENABLED or -Dskiko.vsync.enabled beat this. Needs a restart |
| `ui.render.skia_frames` | `image` | What Skia's GPU layer is handed for each frame. image paints the frame on a CPU surface that keeps its pixels, so a typing frame repaints only what changed, and the layer draws the result; picture records the frame and has the layer replay it. image was about four times faster to the screen on the reference laptop. -Dserenity.skia.layerFrames beats this. Needs a restart |
| `ui.render.cache_capacity` | `64` | Entries each of the renderer's bounded frame-state caches holds. 64 suits a single window; raise it for a session with many surfaces open at once |
| `ui.render.frame_timing` | `false` | Log a [FRAME] timing summary (input, render and paint latency) to the app log every 5 seconds |
| `ui.render.latency_trace` | `false` | Log a [LATENCY] line per keystroke (each stage from key event to paint) and a summary every 5 seconds |
| `startup.warm_up` | `true` | After the first frame, briefly exercise typing and drawing off-screen so early keystrokes are not slow |
| `performance.memory.compact` | `true` | Return unused heap to the operating system sooner (smaller idle memory, a little more collector work). Under G1 it sets MinHeapFreeRatio=10, MaxHeapFreeRatio=30 and G1PeriodicGCInterval=30000; false leaves the JVM's launch values alone. Needs a restart |

| Key | Default | Description |
|---|---|---|
| `window.chrome` | `auto` | Window chrome: auto uses themed chrome on Linux; native preserves OS snap and window animations; native-themed uses Windows system chrome colours; custom is themed and applies after restart |
| `window.preferred.width` | `""` | Preferred desktop window width, in pixels; empty uses the default |
| `window.preferred.height` | `""` | Preferred desktop window height, in pixels; empty uses the default |

Theme: when following the operating system, the theme is checked again at startup and on window focus; picking a theme by hand turns following off

| Key | Default | Description |
|---|---|---|
| `theme.follow_system` | `false` | Follow the operating system's light, dark or high-contrast setting |
| `theme.light` | `light` | Theme used while the operating system is in light mode, and by Toggle Theme from a dark one |
| `theme.dark` | `harbour-dark` | Theme used while the operating system is in dark mode, and by Toggle Theme from a light one |
| `theme.high_contrast` | `high-contrast` | Theme used while the operating system is in high-contrast mode |

| Key | Default | Description |
|---|---|---|
| `lsp.<language>.enabled, .command, .args` | none | Language server overrides, per language: whether its server runs, the command that starts it and the arguments it is given |

Spell check, for prose buffers

| Key | Default | Description |
|---|---|---|
| `spellcheck.enabled` | `true` | Check spelling in prose buffers |
| `spellcheck.languages` | `["en-GB"]` | Languages to check against, as a list of codes such as ["en-GB"] |
| `spellcheck.dictionary_paths` | `[]` | Extra folders to load dictionaries from |
| `spellcheck.words` | `[]` | Words always accepted as correctly spelled |

| Key | Default | Description |
|---|---|---|
| `hotkey.<action>` | none | Hotkey overrides: only the bindings you changed are listed, as hotkey.&lt;action&gt; = ["ctrl+alt+k"]; anything not listed keeps its default, and [] unbinds an action |

| Key | Default | Description |
|---|---|---|
| `hotkey.command.<id>` | none | Keys for any palette command, by its id: hotkey.command.&lt;id&gt; = ["ctrl+alt+k"]; [] unbinds it |

| Key | Default | Description |
|---|---|---|
| `keymap.editor.page_down` | `pagedown` | Key that moves the cursor down a page in the editor |
| `keymap.editor.extend_selection_left` | `"shift+left"` | Key that extends the selection one character left |
| `keymap.editor.extend_selection_right` | `"shift+right"` | Key that extends the selection one character right |
| `keymap.editor.extend_selection_up` | `"shift+up"` | Key that extends the selection one line up |
| `keymap.editor.extend_selection_down` | `"shift+down"` | Key that extends the selection one line down |
| `keymap.command_runner.submit` | `enter` | Key that runs the selected command in the command runner |
| `keymap.modal.dismiss` | `escape` | Key that closes a dialog |
