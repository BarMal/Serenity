# Changelog

## [Unreleased]

### 2026-12-27

- Characters taller than their line, such as the vertical lines of box drawings in some fonts, no longer lose or keep a sliver at a line's edge depending on which line was redrawn last. They now join up from line to line the same way after typing, scrolling and paging (#2634).
- On Windows, italic text in the built-in Monaspace font slants again; it was drawn upright. Halfwidth Korean letters there use the font Windows prefers for them, instead of the one it uses for ordinary Korean text.
- Scrolling is smoother in the default window on Linux, most of all on high-resolution screens. A scroll used to send the whole window to the graphics card again; it now moves what is already there and sends only the rows that are new. In our Linux measurements without a graphics card, drawing a scrolled 4K frame took about 4 ms instead of 11 (#2489).
- The packaged app opens its first frame about 40 to 55 ms sooner on a launch that shows the start page, roughly 9% in our Linux measurements. The start-up cache it ships with now knows the start page as well as an open document (#2422).
- The packaged app opens its first frame about 45 to 50 ms sooner, roughly 8% in our Linux measurements. A library it is built on no longer starts the JVM's management server at launch for metrics nothing reads; attaching a profiler still starts it (#2422).
- Chinese, Japanese and Korean documents open and page several times faster the first time their characters are shown. In our Linux measurements a long Chinese document opened in about 0.2 seconds instead of 1.1 (#2445).

### 2026-12-26

- Typing and paging are faster in text that isn't plain Latin: Cyrillic, Greek, Korean, Thai, Indic scripts, accents typed as separate characters, and emoji. In our Linux measurements a typed letter in a line mixing Latin, Cyrillic, Korean and emoji took about 21 ms to draw instead of 61 ms. Joined emoji and variants like ❤️ are faster to draw the first time. Such text also uses less memory (#3181).
- A focused field such as Find, the command palette or a setting's value now shows a caret of its own, and the document's caret hides until you return to it. In the terminal, the terminal's own cursor moves to the field. The input method's candidates now open at the right place in the settings search.
- The nightly now has builds for 64-bit ARM Linux: a `.deb`, a zip and a runnable jar. They have not been tried on real ARM hardware yet (#2025).
- Linux builds now come as a `.deb` for Debian and Ubuntu beside the zip. It adds Serenity to the applications menu, puts `serenity` on the terminal's path, and offers Serenity under "Open with" for `.md`, `.txt`, `.docx`, `.odt` and `.rtf` files. The zip has the same menu entry, added by running its `install-menu-entry.sh` (#2025).
- The text scale setting offers Auto and Manual. Off drew exactly as Auto has since the screen's scale came to be applied once, so it is gone. A config file or saved session that says `typography.scale.mode = off` (or `none`, `disabled`) opens with automatic text, and the config file is rewritten to say `auto`, with a note saying why (#2389).

### 2026-12-23

- The window opens a little sooner on Linux and Windows (about 15–30 ms in our Linux measurements). Serenity no longer asks Java's desktop integration for Finder-style open-file and quit events there, which only macOS raises; on Linux the question alone started GTK during startup.
- Committing text from an input method over a selection in the document now replaces the selection, as typing does. The selected text used to stay (#2349).
- The terminal interface no longer uses Java's font system to list fonts. On Linux the lists come from fontconfig. On macOS and Windows a terminal session lists only the fonts Serenity ships and the generic families; the window still lists every installed font. The font settings only affect the window (#2660).
- Applying a UI preset is no longer refused for a missing font where the terminal interface cannot tell which fonts are installed.

### 2026-12-22

- Automatic text scale no longer makes text and the interface twice too big on a high-resolution screen (scale 2 or more). The screen's scale was applied twice, once by the renderer and once to the font sizes, so a menu could fill the window. Text now follows the screen's scale once, as it already did with `typography.scale.mode = off` (#2389).
- Copy and paste no longer fail silently. When the system clipboard refuses a copy, the text stays in Serenity's own clipboard and a notice says why; a paste it refuses pastes what was last copied in Serenity, with the same notice. On Linux, Serenity now reaches the clipboard through `wl-clipboard` (Wayland) or `xclip`/`xsel` (X11), and with none installed the notice names them; on macOS it uses `pbcopy`/`pbpaste`, so text beyond ASCII survives. Copying through `xclip` in the terminal UI no longer hangs until another app takes the clipboard.
- Automatic text scale now stays automatic. Saving any setting on a high-resolution screen, or applying a UI preset, could fix the text at that screen's scale (or the preset's), so it was the wrong size on another screen. `typography.scale.mode` set to `auto` or `off` is now taken at its word, and the screen's own scale is no longer written to the config file. If an earlier version already changed yours to `manual`, choose Auto again in the settings.
- Fixed a slow memory leak while text is drawn: each newly shaped piece of text left about 100 bytes behind that were never freed.
- Release and nightly downloads now carry signed build provenance: `gh attestation verify <file> --repo BarMal/Serenity` confirms which workflow run and commit built a file (#2417).
- Text you are composing with an input method now shows underlined inside the command palette, Find, settings and dialog fields, as it does in the document, and the input method's candidate window is told to open at that field (#2349).

### 2026-12-18

- Added `SECURITY.md`: report vulnerabilities privately through GitHub's private vulnerability reporting. The runtime dependencies Serenity ships are now checked weekly against the OSV vulnerability database (#2417), and so is the Java runtime bundled in each published app image.

### 2026-11-15

- `serenity --optimize-renderer` now runs a failed trial once more, and says so as it does and in its report, so one flaky trial no longer voids a mode's measurement; the time it announces is three minutes a trial (12 for the default run, 18 with `--thorough`), which is what a real run took (#2618).

### 2026-11-13

- Added `serenity --optimize-renderer` (with `--thorough` and `--apply`): it measures the GPU layer's image frames, the Skia raster surface and, with `--thorough`, the layer's picture frames on your machine, each twice in a window of its own, and recommends a mode only when it is clearly better, printing the settings to use or, with `--apply`, writing `ui.render.backend` and `ui.render.skia_frames`. It reports where each mode stands against the 16.7 ms typing target (#2489) and says when none reaches it, which is the case on the reference laptop today. Linux only for now; see docs/user/choosing-a-renderer.md (#2618).

### 2026-11-11

- Added `ui.render.skia_frames` (`image` or `picture`, default `image`): what Skia's GPU window layer is handed for each frame. `image` is the default since 2026-11-08; `picture` brings back the recorded-picture replay. It is read at startup, so a change needs a restart, and `-Dserenity.skia.layerFrames` beats it (#2618).

### 2026-11-08

- Made the GPU window layer draw CPU-painted images by default instead of replaying recorded pictures on the event thread. On the reference laptop a keystroke reached the screen in about 32 ms (median) against about 133 ms, and the event thread went from about 20% CPU to about 2% (#2618). `-Dserenity.skia.layerFrames=picture` brings the earlier behaviour back.

### 2026-11-01

- Added `editor.tab_max_width` (cells, 8 to 60, default 28): the widest a tab in the tab strip may be. A width outside the range is clamped to the nearest bound and reported. It is also in the palette's Look settings, under Advanced.

### 2026-10-31

- Brought back `ui.corner_radius` (pixels, 0 to 32, default 12; removed in #1811) and added `ui.docked_corner_style` (`floating` or `flush`, default `floating`) and `ui.pane_header_corners` (`rounded` or `square`, default `rounded`) (#2389). A radius outside the range is clamped to the nearest bound and reported.

### 2026-10-20

- Fixed the terminal interface dropping characters outside the Basic Multilingual Plane (emoji and rare CJK ideographs such as 𠮷): they now insert whole, as one edit, under the same undo grouping as typed text (#2008).

### 2026-10-15

- Added hold-to-summon chrome: hold `Alt+Shift` with `L`, `S`, `T`, `B` or `H` to show the line numbers, status bar, tab strip, scrollbar or pane headers for as long as the chord is held. Press `Space` during the hold to lock the element shown (it stays across a restart, in the session), and press the chord again to dismiss it. An element shows if the config shows it, or it is summoned, or it is locked; nothing summoned is written to `config.conf`, and the layout and renderer share one answer so what is reserved is what is painted. In the terminal, which reports no key release, the chord toggles instead. New settings `ui.summon.modifiers` (default `"alt+shift"`, quoted in the file), `ui.summon.lock` (`space`) and `ui.summon.line_numbers`/`status_bar`/`tab_strip`/`scrollbar`/`pane_headers` (`l`, `s`, `t`, `b`, `h`, or `off`), also in the palette's Interface Layout settings under Summon Chrome. A chord a hotkey already holds goes to the hotkey and is reported like any hotkey conflict. X11 and XWayland auto-repeat, sent as a release and a press together, does not end a hold, and `Alt` used in a chord is not a tap that shows the menu bar. `space` is now a key name in hotkey triggers (docs/user/layout.md, docs/user/keyboard.md).
- Let a config file that pins the layout's chrome be overridden, with a diff first: older builds wrote `editor.line_numbers`, `editor.pane_headers`, `status.placement`, `editor.tab_strip` and `editor.scrollbar` into every new file, and a key you write wins over the layout, so the minimal default and Toggle Layout did nothing for those users. Switching layout now stops to ask when the file sets such a key to something the new layout would change, listing each as `current -> layout`: use the layout for all (the lines are removed from `config.conf`, a backup is kept, and the keys follow the layout again), keep my settings, or choose one by one in the preset diff review. The same question is asked once, on the first launch after upgrading, as a dismissable prompt that does not hold up the start page; the answer is remembered in `~/.serenity/layout-override-reviewed`, and dismissing it keeps your settings (docs/user/layout.md).
- Made Serenity open minimal: the new `ui.layout` setting is `minimal` (the default) or `conventional`. `minimal` starts with line numbers, pane headers, the status bar, the tab strip and the scrollbar all off,; `conventional` is the chrome of earlier builds. Both layouts still start on the start page when there is no file to open. The layout is a base the config file is read over, so any of `editor.line_numbers`, `editor.pane_headers`, `status.placement`, `editor.tab_strip` and `editor.scrollbar` you write still wins. It applies without a restart, in the window and the terminal, from the new Toggle Layout command or the Layout row in the palette's Interface Layout settings; switching moves only the settings you never set, and saving writes `ui.layout` without writing the settings it supplied. New `editor.tab_strip = auto|off` (`auto` shows the strip with two or more files open). There is no migration: an existing config that does not set these keys now opens in the minimal layout, and `ui.layout = conventional` keeps the earlier chrome (docs/user/layout.md).

### 2026-10-14

- Added `performance.memory.compact` (default true): at startup Serenity tells the JVM to return unused heap to the operating system sooner (`MinHeapFreeRatio=10`, `MaxHeapFreeRatio=30`, and under G1 `G1PeriodicGCInterval=30000`), which took an idle window's resident memory from about 520 MiB to about 317 MiB in the footprint study (PR #2266). Set it to false to keep the JVM's launch values. It is read at startup, so a change needs a restart; a value that is not a boolean is reported as an invalid entry.
- Fixed Open File and Save As killing the whole editor on Linux systems without the `org.gtk.Settings.FileChooser` GSettings schema (GLib aborts the process): Serenity now checks for the schema and uses Swing's own chooser when it is missing. New `ui.file_dialog = auto|native|swing` setting (restart to apply)
- Made the menu bar opt-in: the new `ui.menu_bar` setting is `hidden` (the default), `alt` or `visible`, and applies after a restart. `hidden` installs no bar at all, `alt` shows it for a tap of Alt on its own (not `Alt` with another key) and hides it again after a command runs, Escape or focus returning to the editor, and `visible` is the always-on bar of earlier builds. Every menu command stays in the command palette, which a new test checks, and the setting is in the palette's Interface Layout settings (docs/user/menu-bar.md).
- Fixed installing a menu bar into a window that already had one leaving both in a window with Serenity's own title bar; the window now holds at most one bar and takes it out when the application stops.

### 2026-10-12

- Replaced the binary-tree rope with a B-tree (#1900): each node holds 8 to 16 children, leaves hold up to 2,048 characters and are never cut through a surrogate pair, and every node caches its length, newline count and word counts. An edit copies the path to the leaf it touches and splits or merges one node at a time, so a paste or a large delete no longer rebuilds whole subtrees (on a 10 MB document, a 10-100 KB paste went from a median of about 530 us and a worst case of 100-200 ms to about 280 us and 8-11 ms) and the tree stays 5 levels deep where appending or prepending used to grow it from 15 to 20 or more.

## 1.0.0-rc.3 — 2026-10-12

### 2026-10-12

- Added per-document indentation (#2245, #1996 part 2): Tab, Shift+Tab, tab-stop painting, wrap, caret and scroll maths follow the buffer's own indentation, taken from your choice, then the text itself (read from the first 10,000 lines, ignoring blank lines, block-comment continuations and Markdown list text), then the global `editor.tab_size` and `editor.insert_spaces`. The status line shows it ("Spaces: 4", "Tab Size: 4"), Change Indentation picks it, and the choice survives reload and sessions. Existing indentation is not converted.
- Fixed comments and diagnostics (such as spelling marks) on lines shown in the second and later columns of a multi-column pane being dropped (#2242).
- Redrew only the rows that changed in multi-column panes, including their line-number rails and chapter ghosts, instead of the whole pane on every keystroke (#2240, #2244, #2246).
- Settled each font on one thread before anything measures with it (#2250, #2251), so two threads using a font for the first time can no longer leave a kerned font with wrong glyph advances for the rest of the session.
- Stopped printing the unchanged config again on every session save (#2253).

### 2026-10-11

- Added the first commands that create a second cursor (#1994, part of #1951): Select Next Occurrence (`Ctrl+D`, `Cmd+D` on macOS) selects the word at the caret and then adds the next match of the selected text as another cursor, Skip Occurrence (`Ctrl+Alt+K`) swaps the newest match for the one after it, and Select All Occurrences (`Ctrl+Shift+L`) selects every match (up to 10,000). A selection that began as a bare caret matches whole words only, one you made yourself matches anywhere, matching is case-sensitive, and typing then reaches every cursor. All three are in the palette and can be rebound with `hotkey.command.<name>`; the `Ctrl+K Ctrl+D` chord for skipping waits on chord bindings. To free `Ctrl+D`, Split Pane Horizontal moved to `Ctrl+Alt+V` (`Cmd+Alt+V`), and Toggle Notes Pin moved from `Ctrl+Shift+L` to `Ctrl+Alt+P`; a key you set yourself in `config.conf` keeps its meaning (the new default for a command is skipped where you already use that key), while an old file that merely lists the previous defaults moves to the new ones.
- Honoured `.editorconfig` for indentation (#1996, part 3): `indent_style`, `indent_size` (including `tab`) and `tab_width` are read from the `.editorconfig` files above a file, nearest last and up to the first with `root = true`, with section globs per the EditorConfig specification (`*`, `**`, `?`, `[seq]`, `{a,b}`, `{n1..n2}`, path-relative names, `unset`). They rank below a choice made in Change Indentation and above what the text shows, and the status line shows the result. An edited `.editorconfig` is picked up the next time a file is opened or reloaded. Serenity has one width for indent step and tab stops, so spaces use `indent_size` and tabs use `tab_width`.
- Added a scrollbar to editor panes in the GUI (#1998, part 1): a thin bar overlaid on the right edge of each pane in the GUI (the terminal gives it the last column), its thumb sized and placed from the document's visual rows (so wrapped prose is counted by the rows it takes) and never shorter than a grabbable minimum. Drag the thumb to scroll, click the track to page towards the pointer; neither reaches the text beside it. The bar repaints on damage of its own, so a scroll or edit that leaves the thumb where it was repaints nothing of it, and one that moves it repaints that column alone. Its colours come from the theme. Scrollable panels, auto-hide and search and diagnostic markers follow. The bar is on by default; set `editor.scrollbar = false` to remove it, which restores the earlier layout and mouse behaviour, including the terminal's last text column.
- Added Toggle Line Comment (`Ctrl+/`, `Cmd+/` on macOS) and Toggle Block Comment (`Shift+Alt+A`) (#1997): they comment or uncomment the cursor's line, every line of a selection, or the selection itself with the comment tokens of the file's language, keeping indentation, leaving blank lines alone and keeping the selection, as one undo step. A language with no line comment (Markdown, HTML, CSS) wraps each line in its block comment instead. Both are registry commands, so `hotkey.command.toggle-line-comment` and `hotkey.command.toggle-block-comment` rebind them. In a terminal Ctrl+/ arrives as Ctrl+_, which is bound too.
- Made the file type shown in Save As and used for formats agree with the language table the editor and language servers use (#1897): `.tsx`, `.kt`, `.rb`, `.sbt` and `.h` now classify the same everywhere, and `.mjs`, `.cxx` and `.markdown` are known to the language table.

## 1.0.0-rc.2 — 2026-10-11

### 2026-10-11

- Made the tab width and what Tab inserts settings (#1996, part 1): `editor.tab_size` (1-16, default 4) and `editor.insert_spaces` (default true), under Editor > Indentation. Tab inserts that many spaces or one tab character, Shift+Tab takes one level off, and a tab character is painted, wrapped and given its caret and horizontal scroll at the same width on the cell grid (tab stops count from the start of the row). Detection on open, a status-line indicator and `.editorconfig` follow.
- Cut the bytes the terminal UI writes per frame (#1895): a style change now sends only the attributes that changed (and the terminal's attributes carry over from one frame to the next, reset when you leave), the cursor moves by the cheapest means (relative moves, carriage return and line feed, or rewriting a short unchanged gap) instead of an absolute position for every run, and a viewport scroll is handed to terminals that advertise scroll regions (DECSTBM with SU/SD) so only the rows it exposes are repainted. A typing frame drops from about 67 bytes to about 31, and a one-line scroll of an 80x24 screen from about 3.4 KB to about 0.11 KB; terminals without scroll regions repaint the moved rows as before.
- Made eco mode (`--eco`, `SERENITY_ECO=1`) cut the work that dominates prose typing, not only the frame rate (#1886): besides the 30fps cap it holds the caret steady (no blink wake-ups), hides chapter ghosts, and waits 500ms instead of 150ms after you pause before spell check re-analyses the document and the outline re-parses. The new settings behind it work on their own: `editor.cursor.mode = steady` (also in Cursor Style), `document.chapter_ghosts`, `document.analysis_debounce_ms` and `document.outline_debounce_ms`; the Toggle Chapter Ghosts command still flips ghosts for the session, and a spell-check wait that never goes quiet is still bounded, now at four times the debounce (at least a second).
- Added a large-file policy (#1867): a file above `editor.large_file.warn_above_chars` (default 5,000,000 characters) opens with a warning, and above `editor.large_file.tooling_off_above_chars` (default 20,000,000) it also goes without language servers and spell check, which would otherwise re-read the whole text on every change. A document that grows past the limit is closed on the server and one that shrinks back is announced again. `editor.large_file.optimizations = false` keeps the warning and switches nothing off.
- Made Go to File honour `.gitignore` (#1892): the project walk follows `.gitignore` and `.ignore` files (nested, negated and anchored patterns), `.git/info/exclude` and the global excludes file, skips compiled binaries, and no longer stops at 20,000 files. The tree is walked once per project, listings appear while it runs ("indexing..." in the title), and later opens re-read only the directories that changed.
- Made the file finder and other large pickers keep up with typing (#1926, #1921): a keystroke over more than 500 files, or a buffer search over a large open text, shows what you typed at once and matches in the background, only the files the previous query matched are scored when the query is extended, the best 200 are picked without sorting the rest, and Enter settles a search still running so it never opens a row of an earlier query. Grapheme boundaries between plain ASCII characters no longer go through the Unicode break iterator.
- Fixed the pane text staying where it was when the tab strip appeared or went away (#2229): going from one buffer to two, or back, shifts every pane row, and the whole canvas is now repainted and presented rather than only the part reported as changed.
- Stopped the interface scene being built under a lock (#1915, #1906): painting, hit-testing and accessibility no longer wait on one another, hit-testing uses geometry built with its own fonts, and a frame is repainted for the damage of the model it draws.
- Measured kerned text and ligature code fonts from one shaped stretch shared with drawing instead of a text layout per row (#1888, #1859).
- Cut panel layer buffers to the panel's bounds, built overlays once per frame, and presented the canvas without Swing back buffering or a redundant black fill (#1869, #1875).
- Decoded language-server frames in bulk and parsed their JSON from bytes (#1850), and shared one chrome layout across the keystroke's scene, accessibility, hit-test and toolbar paths (#1919), with selection word and character counts read from rope summaries (#1947).

### 2026-10-10

- Kept spell-check squiggles and language-server diagnostics on their text while you type (#1929, #1924): each edit moves them with it at once instead of leaving them on the old line until the next check, deleting a flagged word clears its squiggle immediately, and a diagnostic spanning several lines now marks every line it covers. Spell check also starts at most a second after you begin typing however fast you type, and a check that finishes while you are still typing is kept (moved over what you typed) instead of thrown away.
- Removed the Inline Lens Markdown view (#1846, #1860, #1840, #1842): it painted the whole pane as one image through Flying Saucer, which could show a stale picture misaligned with the live text while typing, re-laid the pane out on every scroll, and swapped one row for several when a wrapped block was revealed. Live Preview now covers it, drawing the rendered text through the editor's own text pipeline with the active block's source editable in place; a saved `inline-lens` setting or session loads as Live Preview. The Markdown preview window of the terminal UI still uses Flying Saucer.
- Waited out the find, outline, spell-check, Markdown-preview, auto-save and edit-idle session-save delays with one long-lived timer fiber instead of a new fiber (and a cancelled one) per keystroke; the timer parks, waking nothing, while no edit is waiting (#1928).
- Made opening and saving large text files cheaper (#1910, #1867): a file is decoded straight into rope leaves and saved by streaming them through the encoder, so a 200MB file opens in about 2.2s instead of 4.1s with a quarter of the allocation and a third of the peak heap (2GB heap cap), and saves with 40% of the allocation; bytes, encoding, BOM and line endings round-trip exactly.
- Made the first keystrokes after startup cheaper (#1931): the spell-check dictionary is parsed in the background as soon as the first frame is up instead of when the first edit asks for it, and the startup warm-up now types into its seeded document (the seed was being rejected, so it ran on an empty one) and drives typed bursts, single keys and movements through the same input batches as real typing, with letters that never repeat, so the code the first keystrokes run is already compiled.
- Repainted the line numbers, pane headers, spacers and status row only when their own content changes, instead of on every frame (#1839): a keystroke now redraws the line numbers of the rows it touched and nothing else of the chrome, which removes about a quarter of a typing frame and the few pixels of line-number ink that were left over the first text column after a repaint. Scrolls and wrapped rows pushing the text below them down now move the pixels the previous frame already drew instead of drawing every row again (#1833), and line numbers are drawn from a small cache of rendered digits.
- Made typing in large documents cost what the edit costs, not what the document weighs (#1870, #1848, #1855, #1923): a keystroke in a rich-text document compares and repaints only the paragraph it touched (rows of other paragraphs are kept, and the toolbar and outline no longer flatten every paragraph); a Markdown document's headings are kept up to date by re-parsing only the blocks around the edit, shared by the outline, chapter ghosts, the notes pane and chapter renumbering, so none of them parses the whole text on an edit or an Enter; and a "Chapter N" line inside a fenced code block is no longer renumbered.
- Rendered Markdown headings, lists, quotes, rules and tables in Live Preview and Read: heading hashes are hidden and the text set larger and bold by level, bullets, numbers and task boxes are drawn bold and muted (a finished task's text dimmed), quote marks are muted with the text in italics, a thematic break or a table's delimiter row becomes a drawn line, and a pipe table's pipes are muted with its header in bold. Live Preview shows the source of the line the caret or a selection is on, Read hides it everywhere, and the caret skips hidden hashes. The pinned Markdown preview panel shows these again, since it draws through the same pipeline. A line of `=` or `-` directly under a paragraph is a setext heading (its text set like a heading, the underline drawn as a line), `~~struck~~` text is struck through with its tildes hidden, and a table's cells are padded so its pipes line up from row to row, with the column alignment from the delimiter row's colons; the padding is an extra advance on a column, honoured by wrapping, caret stops, hit-testing and selection like a hidden column is (#1631, slice b).
- Ended the typing quiet window with one long-lived timer fiber instead of a new sleeping fiber for every keystroke or input batch that extended it, so a typing burst no longer starts a fiber per key (#1985, #1928).
- Added Live Preview and Read to the Markdown view setting (`editor.markdown_view = live-preview` or `read`, Live and Read in the Markdown toolbar, Toggle Markdown Read Mode in the palette): strong and emphasised text is set bold and italic and code spans in a monospaced face on a raised background, with the `**`, `*`, `_` and backtick markers hidden. Live Preview shows the markers only on the lines the caret or a selection touches; Read hides them everywhere, and the caret skips over them. Hidden columns take no width in wrapping, caret stops, hit-testing or selection, and fenced code stays as written. The pinned Markdown preview panel now draws the document through this same text pipeline (read mode) instead of a rendered image, so it no longer shows headings, lists or tables rendered until those land in the editor itself (#1631, slice a).
- Moved UI Presets to a top-level settings group beside Workspace, with one flat Edit Preset page (rename, preset actions, cursor, fonts, document defaults and spell check, no nested pages); the preset's three font families are picked with inline carousels like the other preset settings (#1682).
- Cut memory churn in the GUI (#1798): the wrapped-line cache now holds at most 262,144 characters instead of a million, so the leftover copies of an edited paragraph pin about 15MB rather than 100MB; a spelling squiggle is drawn without building a list per frame; and loading a Hunspell dictionary no longer re-derives its compound-rule flags for every entry, which allocated about 500MB at launch.
- Cut more allocation in the GUI (#1798): the window's frame images no longer grow to a third full-window image when a paint overlaps two frames (the render thread waits up to 50ms for the paint instead), a measured line no longer allocates attribute objects for every grapheme, a rope line inside one chunk is copied once, and a Hunspell dictionary builds its stem table in one pass.

## 1.0.0-rc.1 — 2026-10-10

### 2026-10-10

- Stopped a text setting that reads as a number (a comment author of `4e9`, say) coming back changed after a save: it was written bare and read back as the number 4000000000. It is now written quoted whenever the loader would read it as anything but the same text.
- Made the settings pages under Edit Preset change that preset, not the live settings: cursor, fonts, document defaults and spell check are saved into the preset being edited, the pages show that preset's own values, and a built-in preset refuses the edit. Panel layout is no longer on the preset pages (Overwrite Preset captures it), Create New Preset is now just Save As New Preset, and every settings group has a unique id (#1682, part 1).

### 2026-10-09

- Added recent folders to Open Recent: every folder opened as the project root, by Open Folder, on the command line or handed over by a later launch, is remembered (most recent first, once however its path is spelt, twenty at most) in an Open Recent Folder submenu beside Open Recent and on the start page after the recent files, and choosing one opens it in the Explorer as Open Folder does. They are saved with the session (schema version 6; an older session loads with none), the start page leaves out a folder that has gone, and Clear Recent now forgets the folders as well as the files.

### 2026-10-08

- Made the start page and Cmd+O on macOS offer one "Open..." that takes a file or a folder, through the native open panel with both choices on, as VS Code, Zed and Pulsar do: a folder opens in the Explorer and leaves the start page, a file opens in a buffer, and cancelling changes nothing. Windows, Linux and the terminal keep Open file and Open folder, the palette lists Open File..., Open Folder... and, on macOS, Open..., and if the macOS panel cannot be shown the dialog failure notice says why. The macOS File menu is not built yet, so its Open... entry is ready but not visible.
- Stopped Backspace, Delete and typing doing nothing after a selection collapsed onto its own anchor (Shift+Right then Shift+Left, Shift+Left at the start of the document, Shift+End at the end of a line): a selection that selects nothing is now no selection, so the edit lands, dirties the buffer and is undoable.
- Bound Cmd+Backspace and Cmd+Delete to delete to the start and the end of the line, and Option+Delete to delete the word forward, each deleting the selection instead when there is one and working at every cursor; Shift+Backspace and Shift+Delete now act as Backspace and Delete instead of being dropped.
- Split "Open file or folder" on the start page into Open file and Open folder, added an "Open Folder..." command to the palette and File menu, and made the folder picker work: a folder chosen in the native dialog opens in the Explorer and leaves the start page, a folder passed to Open File now says it is a folder, and a native dialog that cannot be shown reports why instead of only logging it.
- In the terminal, where there is no native dialog, Open folder (start page and palette) now opens a dedicated Open Folder form instead of the generic Open form: it lists folders only, `Enter` browses into the folder named in the Path, `Tab` descends into the highlighted one, `Ctrl+R` opens the shown folder in the Explorer, and `Esc` cancels.
- Put away the code-only panels, such as the project output, whenever the mode changes to prose, not only for the mode command: a config file edit, a workflow preset and Reset Settings now do the same, in the same write as the mode change.
- Made leaving code mode release the language servers: open documents are closed, servers are shut down and exited, and their diagnostics, semantic tokens and progress are cleared, and entering code mode opens every document that has a language and a file again, whether the mode changes by command, workflow preset or an outside edit of the config file.
- Asked before leaving code mode while a build, test or run task is running, offering to stay or stop the task and switch; a mode change nobody was asked about, such as a config file edit, stops the task and says so.

### 2026-10-06

- Turned spell check on by default with British English (`en-GB`) as the language, bundled the LibreOffice en_GB Hunspell dictionary so it works with nothing installed, and read language codes in any casing (#2070, #2060).
- Drew a misspelling as a red squiggle in the theme's error colour instead of the shared diagnostic background, which read as a warning or search highlight; a terminal underlines the word in the error colour (#2070).
- Held dictionaries as stems and affixes rather than expanding every surface form at load (12.8 MB of heap instead of 38.6 MB), and checked prose word by word, skipping code, HTML tags, URLs, email addresses, link targets and front matter, so correct British prose is no longer flagged (#2070).
- Offered ranked corrections for a misspelling from a right-click menu, with Add to Dictionary, Ignore Once and Ignore All, plus Show Spelling Suggestions, Ignore Misspelling Once and Ignore Misspelling Everywhere in the command palette; choosing a correction is one undoable edit (#2070).
- Repainted diagnostics that arrive without moving a line, such as spell check finishing or being switched off, which previously stayed stale until the layout changed, and under the command runner until it closed (#2070).
- Named every configured language that has no dictionary in the missing-dictionary notice, with a `hunspell-<lang>` package suggestion for each, instead of only noticing when no language resolved at all (#2083).
- Kept every valid setting when one config value is invalid: the bad value falls back to its default and is listed with its key and reason on the start page, an unparseable file is left untouched with saves refused, and a hotkey clash costs only the clashing binding rather than every hotkey (#2071).
- Saved the config by patching only the lines that changed, so a hand-written file keeps its comments, ordering, key spellings, line endings and unrecognised keys, and made a timestamped backup before replacing an invalid value or a newer-version file (#2071).
- Added export of a manuscript as DOCX or EPUB 3 from an "Export Manuscript..." palette command (also `export-manuscript-docx` and `export-manuscript-epub`), compiled from an optional `manuscript.conf` with chapter detection, title page, dedication, end marker, replacements and Modern and Classic presets (#2064).
- Localised the EPUB navigation headings, title page, dedication and untitled-chapter titles for English, French, German, Spanish, Italian, Portuguese and Dutch, with `labels.*` overrides in `manuscript.conf` (#2077).
- Kept raw HTML in Markdown manuscript sources as meaning rather than dropping it: `<b>`, `<i>` and `<u>` become marks, `<br>` a line break and `<hr>` a scene break, and any other tag is stripped with its text kept (#2077).
- Counted words by Unicode word boundaries (UAX #29), with ideographs and kana counted one per character and hyphenated compounds counted once, and characters by grapheme cluster, kept incrementally in the rope so edits stay cheap (#2053).
- Stopped Ctrl+Left and Ctrl+Right at dictionary words in spaceless CJK text and treated an emoji sequence or flag as one stop, and added sub-word motion through camelCase, PascalCase and snake_case on Ctrl+Alt+Left and Ctrl+Alt+Right, with Shift-extend variants (#2053).
- Bound macOS Redo to Cmd+Shift+Z, keeping Cmd+Y as a secondary, and added Ctrl+Shift+Z beside Ctrl+Y on Windows and Linux (#2080).
- Searched Find from the caret and wrapped, with Alt+C, Alt+W and Alt+R toggling match case, whole word and regular expressions, an invalid expression shown as an error, matches capped at "1000+", and visible and current matches highlighted in the text; F3 and Shift+F3 no longer land on stale offsets (#2058).
- Added safe mode (`--safe-mode`, or "Restart in Safe Mode" in the palette), which starts with default settings, a scratch session, and no language servers, spell check or project tasks, and never writes config; `--reset-config` and `--reset-session` and a "Reset Settings" command move the files aside to timestamped backups (#2047).
- Started in safe mode automatically after two unfinished starts in a row, with a notice and a prompt offering "Restart normally" (#2047).
- Forwarded a second launch's file arguments to the running instance and exited, and fell back to a clearly flagged temporary session when the running instance cannot be reached; retried the lock on Windows, where a killed process's lock is released asynchronously (#2037, #2057).
- Moved a corrupt or newer-schema session aside to a timestamped backup before anything can save over it, salvaged its unsaved text to plain files, and showed a "Session not restored" prompt (#2037).
- Answered language-server requests (configuration, capability registration, progress, `showMessageRequest`, `applyEdit`), restarted a crashed server with backoff and reopened its documents, released a server with no open document after 30 seconds, and showed server progress in the status line (#2048).
- Drained language-server stderr into a size-capped `~/.serenity/logs/lsp-<language>.log`, since a chatty server filled the pipe and blocked every request, and bounded connection release so a hung server cannot hang shutdown or restart (#2066, #2072).
- Dropped diagnostics and semantic tokens a server publishes for documents with no open buffer, and forgot the undo history, chapter ghost cache and language-server data of closed buffers (#2075, #2063).
- Replaced Swing's `RTFEditorKit` with a native RTF reader and writer handling Unicode escapes, code pages, headings, tables and pictures, with malformed input reported instead of thrown (#2052).
- Measured slanted font faces through their layout advance rather than the sum of their glyph advances (#2045).
- Listed watched directories ourselves on macOS, where the JDK's watcher re-scans only every ten seconds, so external edits surface promptly, and stopped watching files while the window is unfocused, rechecking everything once on focus (#2044, #2074).
- Skipped session writes when nothing changed, encoded the config only when it changed, and made the edit-idle session save cost what changed rather than everything that is open (#2076, #2061).
- Bounded the Markdown preview image caches by bytes (96 MiB) rather than entry count, whose worst case exceeded 1 GB, and cached decoded local images instead of re-reading them on every render (#2067).
- Stopped silent project tasks scheduling timers and gated frame-timing recording behind its report (#2059).
- Licensed Serenity under GPL-3.0-or-later and shipped the licence, the Monaspace font's OFL text and a generated `THIRD-PARTY-NOTICES.md` in the jar and all three app images, opened read-only by a new "Show Licence and Notices" palette command; CI fails when a runtime dependency has no notice or the file is stale (#2041).

### 2026-10-05

- Showed failed saves, save-as, session saves, opens and reloads as non-modal corner notices naming the file and the cause; errors stay until dismissed, other notices dismiss themselves, and Escape closes them (#2035).
- Scrolled the explorer, outline, comments and diagnostics panels independently of their selection, so the wheel scrolls without moving the highlight and PageUp, PageDown, Home and End work in every list panel (#2036).
- Pasted a whole-line copy, made with Copy or Cut and no selection, as a line above the caret line, normalised line endings in clipboard text, and added a "Paste from History" picker over a bounded clipboard history (#2034).
- Made the Writing preset enable smart punctuation, spell check, typewriter scrolling, paragraph focus and a words and goal status line, hold the text column at `typography.prose.measure` (66ch) in prose mode, and keep the user's theme instead of forcing dark (#2032).
- Handled decade apostrophes in smart punctuation and made Markdown formatting toggles aware of code (#2032).
- Centred the cursor on the painted wrap in rich-text buffers, so row counts follow per-run fonts and drop caps (#2040).
- Checked a file's revision by stat first and hashed at most once per save: on a 10 MiB file a save reads 36 KB instead of 10 MB and focus-in reads 25 bytes (#2038).
- Wrote sessions in a single write, retried a refused rename, and watched files with the platform's own watch service, debounced and without idle wakeups (#2038).
- Offered to recover unsaved session edits that differ from the file on startup, keeping the recovered text by default or opening the file from disk (#2011).
- Added a Reopen with Encoding command, for files whose encoding was detected wrongly (#2011).
- Advanced a buffer's content version on every edit, so a debounced outline parse of earlier text is no longer accepted after newer typing (#2011).
- Repainted a few disjoint rects instead of one rect from the caret row to the status row (77 to 98 percent of the window), let pane headers and status chrome join the bounded repaint, and translated damage into screen rows rather than whole wrapped paragraphs (#2033, #2013).

### 2026-10-04

- Protected user writing on save: fsynced the temporary file and directory, wrote through symlinks and hardlinks instead of replacing them, and decoded non-UTF-8 text losslessly so saving writes back the original bytes and BOM (#1969).
- Stopped the comment lens losing drafts: source-code comments stay read-only, an emptied draft deletes the comment rather than saving the word "Comment", edits are grapheme-aware, and duplicate comments resolve by index (#1969).
- Made smart punctuation prose-only, so `--` is an en dash and `---` an em dash, code buffers and Markdown code are skipped, and each substitution is its own undo step (#1970).
- Reached whole notches with high-resolution trackpads, whose wheel gestures were dropped because the integer rotation they report is 0 (#1970).
- Edited the Find query as a real text field, with a caret, Delete, word deletes, paste and grapheme-safe Backspace, instead of appending and trimming a string (#1976).
- Let global hotkeys run any command by id (`hotkey.command.<id>`), through the same availability checks as the palette (#1973).
- Let peeks (hover, definition, references and the read-only comment lens) show without taking focus, closing on Escape, and passed any other key that closes one through to the editor instead of swallowing it (#1971).
- Kept gutter line numbers clear of the divider by right-aligning them in pixels, and pinned the GUI caret to the cursor (#1981).
- Kept the cursor centred in long wrapped paragraphs by no longer clamping the row offset, and re-placed it on resize (#1982).
- Centred a typing burst's run of keys once rather than once per key, so a fast batch no longer drains slower than it queues (#1988).
- Re-wrapped an edited paragraph incrementally, equal to a cold wrap, and followed an edit between two ropes in O(depth + changed region) (#1972, #1968).

### 2026-10-03

- Removed all animations, the animation ticker and motion configuration, which takes out the panel, caret glide, selection and column-sweep motion added from 2026-09-18 to 2026-09-19; config files and sessions that still name the removed settings load, with each key reported once as removed and ignored (#1815, #1807).
- Removed window translucency, rounded window corners and the Transparent theme (#1814).
- Removed the companion sprite pane added on 2026-09-06, its panel and its `ui.companion_sprite.*` and `ui.visual_flair` settings (#1813).
- Removed panel shadows, sheen, rounded corners, glass and blur: panels now draw as opaque `theme.panel.background` with square corners and a plain border at `ui.outline_thickness` (#1811).
- Removed the scanline and glow post-processing pass and its `ui.post_processing` setting (#1807).
- Fixed a GUI layer-cache leak that pinned another full-window image every frame, about 400 MB at 1500x1000, and kept the garbage collector thrashing (#1799).
- Cut the cost of typing in word-wrapped prose by caching wrapped lines shared between state updates and rendering, measuring each wrapped paragraph once instead of every row, indexing visual rows per buffer, and drawing lines from measured runs (#1804, #1819, #1806, #1817).
- Presented only the repaint clip and filled carets instead of overlaying a full-window image, paced frames by deadline, and applied queued input in batches (#1803, #1802, #1820).
- Stopped docked panels adding about 60 ms to every 2x frame and cached panel layers repainting on unrelated edits (#1805).
- Added AppCDS launch flags to the desktop packages, a startup warm-up after the first frame, and native Wayland toolkit selection (#1818).

### 2026-10-02

- Kept placeholders anchored as edits land around them, instead of drifting onto unrelated text (#1776).
- Added chapter notes: hidden buffers, note keys, a ghost outline and a following notes pane (#1789).
- Stacked peeks above the comment lens rather than replacing it, returning focus to the lens when a peek is dismissed (#1792).
- Added a per-mode setting for where Escape from a panel returns focus, the editor's active pane (default) or whatever had focus before, as `ui.panel.escape_returns_to.code` and `.prose` (#1791).
- Stepped Ctrl+Tab and Ctrl+Shift+Tab from the buffer in the active editor pane when a panel or modeless modal has focus, rather than jumping to the first buffer (#1790).
- Added Home, End, PageUp and PageDown to modals, and Tab to the contextual toolbar (#1788).
- Kept modals focused over the command runner, and dismissed a modeless modal on a click outside it (#1787).
- Restored focus through history when workflows, close prompts and peeks end (#1786).
- Grouped Settings > Keys by where each binding applies: Global, Editor, Command Runner, Dialog, Panel and Peek (#1785).
- Removed the panel pin selections left behind by the old per-panel Settings rows (#1794).

### 2026-10-01

- Added a fuzzy "Go to File" finder on Ctrl+E (Cmd+E on macOS) over the files under the docked explorer's root, skipping hidden directories and build output and capped at 20,000 files (#1783).
- Added a generic list picker with a query, filtering, previews and a dismiss command, and moved the session pickers, the theme chooser (live preview, Escape restores) and file search, now "Search in Open Files", onto it (#1768, #1779, #1781, #1782).
- Moved focus between panes and panels with Alt+Arrow, rebindable like any hotkey (#1767).
- Navigated inside every panel from the keyboard: Outline, Comments and Diagnostics answer Up, Down, Home, End, PageUp and PageDown and open the highlighted row with Enter, and the explorer gains Home, End, PageUp and PageDown (#1775).
- Arranged panels from one list in the Panels settings, ordered by edge, instead of cycling edges per panel; Alt+Up and Alt+Down move a panel past its neighbour or into the next edge (#1774).
- Generated per-panel commands from the panel registry: `toggle-<panel>-panel`, `focus-<panel>-panel` and a single `toggle-maximise-panel`, and registered project output and the companion as panels (#1765, #1764, #1763).
- Asked before a plain Save drops a buffer's formatting, offering Save As a rich document, Save without formatting, or Cancel (#1773).
- Refused formatting in code files with a notice, asked first in plain-text files, and added a Convert to Rich Text command that Markdown files refuse (#1762).
- Formatted Markdown files by editing their source: bold, italic and underline toggle `**`, `*` and `<u>` around the selection and headings set the `#` prefix, as one undoable edit (#1766).
- Asked "save changes before closing?" through the generic Confirm prompt (#1771).
- Greyed out project commands with the reason "No project detected." when no supported project encloses the file, instead of hiding them (#1761).
- Hid GUI-only settings in the terminal unless Show All Settings is on, each led by "Inert in TUI mode" when shown (#1760).
- Drew rounded box-drawing frames around floating surfaces and panels in the terminal, and showed the terminal's own backdrop through translucent panels (#1772, #1780).
- Painted a column-mode caret in the one column that owns it, and wrapped column-mode viewport anchoring at the rendered column width so page flips no longer arrive late (#1778, #1777).
- Added commands typed by family (Core, Code, Prose) and frontend support (both, or GUI only), so the palette and settings scope what they offer by app mode and frontend (#1756).
- Listed explorer directories from one place, including a restored session's explorer, which was never listed; panels now show loading, error and empty states, a failed listing is reported rather than only logged, and a directory is re-listed after a change made outside the editor (#1755).
- Kept the Outline, Comments, Diagnostics and Markdown preview panels in step with the active document, where they had been snapshots taken at pin time that went stale on edits and tab switches, and Diagnostics was always empty (#1754).
- Kept docked panels when restoring a session, which previously dropped them and fell back to the pre-restore state (#1753).
- Added a shared set of widget interaction models and drove the context menu from the keyboard with them (#1757).

### 2026-09-30

- Added count-driven columns for the e-reader layout, with live stepper settings (`columnCount` unset means Auto, as before) (#1752).
- Wrapped vertical navigation at the column width in multi-column layout, where Up and Down had wrapped at the full editor width and moved the cursor incorrectly (#1750).

### 2026-09-29

- Added multi-line drop cap paragraphs, rendering a paragraph's first character as a large glyph spanning several lines, with a `paragraph-drop-cap` command (#1749).

### 2026-09-28

- Added word goals: a target word count for the active document, shown as progress in the status line, for example "342 / 1000 words (34%)" (#1748).
- Added darlings: cut a passage to a parking area instead of deleting it, and restore it later (#1747).
- Added placeholders, a to-do marker at a buffer position carrying a short sticky note (#1746).
- Added live chapter-heading renumbering for Markdown prose: a heading shaped like "Chapter <number>", optionally followed by ": Title", keeps its number in sequence as chapters are added, removed or reordered (#1745).
- Added smart punctuation autoformatting while typing (`editor.smart_punctuation`, default off): straight quotes become curly quotes, `--` an em dash and `...` an ellipsis (#1744).

### 2026-09-27

- Stopped the spell checker stat-ing every candidate dictionary file on each keystroke, caching dictionary fingerprints and invalidating them through the file watcher (#1736).
- Stored rich-text documents as a balanced tree keyed by paragraph boundaries, so a range edit rebuilds only the paragraphs it changes instead of the whole list (#1735).

### 2026-09-25

- Saved command runner recents with each session, so commands used in one session no longer leak into another (#1720).
- Kept a buffer open when its close-save fails, where choosing Save in the close prompt closed it whatever the outcome and lost the edits on a failed write or an external-change conflict (#1718).

### 2026-09-24

- Ran file saves, save-as, force-save, reloads and opens on a per-file lane with versioned results, and fixed the save, open and restore data-loss bugs it exposed (#1711).
- Kept theme chooser, theme creator and file search from dropping out of the command palette's recents when run from it (#1715).
- Closed background tabs by id from the close affordance, with mouse hit-testing made a pure function of the event and state (#1703).

### 2026-09-23

- Failed fast when the terminal shell cannot build a real system terminal, instead of silently falling back to an unusable dumb terminal that left a blank screen and echoed keystrokes as control characters, as happened on Termux with OpenJDK 25 (#1668).

### 2026-09-21

- Added LSP Find References and Rename Symbol (#1620).
- Added a keyboard equivalent for tab drag-to-reorder, bound to Ctrl+Shift+PageUp and Ctrl+Shift+PageDown (#1618).
- Added "Save Session As...", "Open Session..." and "Rename Session..." to the command palette, which had no route to the existing named-session support (#1622).
- Exposed the tab bar to the accessibility tree (#1619).
- Painted a close glyph on each tab at its clickable close region, and fixed tab drag hit-testing and a state validation bypass found in a codebase audit (#1613).
- Preserved a file's line endings across an edit and save, so a buffer reproduces the file it was loaded from (#1616).
- Added a typographic spacing scale for UI chrome, gave GUI chrome spacing a surface-aware default so content no longer sits flush against every edge, and insetted overlay and docked-panel glyphs from their borders (#1614, #1621, #1615, #1617).
- Added a preset diff-toggle review surface with a reusable checkbox row for settings, and made the command-runner cursor gap and settings rows surface-aware (#1629, #1630, #1628).

### 2026-09-20

- Added tabs: click to switch buffer, a close affordance per tab, drag to reorder, overflow handling and a new-tab affordance (#1601, #1602, #1608, #1607, #1609).
- Rendered N columns side by side for the e-reader layout, with text flowing from column to column and the cursor and selection in the column that holds them (#1599).
- Gave each column its own line-number rail in column mode with word wrap, resolved mouse clicks per column, and added horizontal scrolling with Shift+wheel for column navigation (#1604, #1606, #1597).
- Fixed column mode never rendering in the real render and hit-test path, and a column-mode viewport performance regression (#1589, #1590).
- Opened a directory as a project root from the terminal Open dialog, where selecting a directory only descended into it (#1603).
- Discovered OS-installed Hunspell dictionaries, such as `hunspell-en-gb`, for zero-config spell check when `dictionary_paths` is empty (#1600).
- Added an "add to dictionary" action for the word flagged at the cursor, so one false positive no longer needs hand-editing the Accepted Words setting (#1596).

### 2026-09-19

- Added caret glide motion and a selection grow and settle animation (#1580, #1581).

### 2026-09-18

- Added panel scale-in and scale-out motion, with an easing and spring library and general tween infrastructure behind it (#1578, #1575).
- Added column mode (e-reader layout): a global toggle with target width and gap settings, viewport math, cursor placement, navigation, column rendering and a sweep animation (#1572, #1573).

### 2026-09-17

- Added the tab strip: geometry, composition, painting and hit-testing (#1558).
- Fixed comment lens, diagnostic highlighting, spell check, LSP cache, scroll, accessibility, command-runner and TUI mouse bugs; scrolling had assumed every pane fits the same number of rows regardless of its font (#1555).
- Retired the title-bar window sitter decoration in favour of docking its typing-reactive behaviour onto the companion sprite panel (#1556).

### 2026-09-16

- Made line numbers configurable by side (left, right or both) with margins and padding in cells, independent of interface density, and scaled prose font size (#1544).
- Made the interaction model cohesive: one context, one status line, settings grouped by task and the palette aware of context (#1546).
- Fixed the terminal read loop discarding end-of-input and expiry results while draining buffered bytes, which could drop characters typed in a burst on kitty (#1554).

### 2026-09-14

- Added Alt+Backspace as an alternate for delete word backward (#1320).
- Added a return-to-start-page command (#6).
- Made the paint worker thread a daemon (#1543).

### 2026-09-13

- Added fuzzy subsequence search and most-recently-used ranking to the command palette, opened it to recents, and gave it an explicit no-results state (#1492, #1493).
- Made semantic tokens the only syntax highlighting, on a new semantic tokens protocol layer (#1505, #1520).
- Added incremental LSP `didChange` sync, falling back to full text (#1494).
- Moved grapheme walking, word-wrap line breaking (UAX #14) and character width onto ICU4J (#1516, #1523, #1521).
- Added a TUI accessibility bridge (#1496).
- Collapsed the three command-palette density settings onto one Interface Density setting (#1487).
- Added numeric stepping and one-key reset to settings with no typing required, and normalised inconsistent value ranges and input paradigms across them (#1490, #1489).
- Painted the gutter and body divider as one continuous stroke (#1488).
- Made session-file and index writes crash-atomic (#1497).
- Fixed a selection-highlight redraw that silently dropped a run's font style (#1486).
- Added a win32-input-mode fallback for Ctrl+Backspace in Windows Terminal (#1504).
- Made `UndoState.boundedPush` O(1) amortised at steady state, and scoped terminal diff scans to the rows that changed (#1538, #1509).
- Preserved DOS attributes on Windows when saving (#1519).

### 2026-09-12

- Copied only POSIX permissions in the atomic file writer rather than the whole file's attributes (#1502).
- Reported DOCX and ODT decode failures through the return type instead of throwing (#1495).

### 2026-09-11

- Implemented free-form `COMPOUNDFLAG` compounding and `CHECKCOMPOUND*`, `CHECKCOMPOUNDPATTERN` and `ONLYINCOMPOUND` validation in the spell checker (#1437, #1438).
- Dropped legacy config-key compatibility (#1479).

### 2026-09-10

- Docked pinned panels in the workspace tree as the sole source of truth, and persisted the workspace tree and dock topology in UI presets (#1399, #1398).

### 2026-09-09

- Made pane splitting and closing reachable as user features, closing a pane undoable, and panel pin and unpin undoable (#1393, #1394, #1395, #1396).
- Added an explicit modal dialog layer outside the UI surfaces (#1397).

### 2026-09-07

- Fixed the editor pane zooming out and shedding ghost glyphs a little more on every Up or Down keystroke in the command runner, by blitting whole-surface layer buffers 1:1 instead of through the cell grid and device-scale transform (#1352).
- Fixed arrows and kitty-style Backspace splitting into Escape plus literal characters on non-tty input such as git bash on Windows without winpty, by timing the lone-ESC decision with a Cats Effect timer rather than JLine's timed read, and translated JLine's Windows `0xFFFF` Backspace quirk at the read boundary (#1352).
- Fixed the GUI hanging after the in-app Quit, which exited only through the window's close control, and stopped late resize and focus callbacks during shutdown being logged as crashes (#1352).

### 2026-09-06

- Added the panel framework: registration, a palette toggle, corner-stack layout, and command and keyboard resize (#1317).
- Added a mode and tab-list corner widget with a glyph indicator and tab switcher (#1312).
- Added a toggleable companion sprite pane in the GUI and TUI with visual flair levels (#1290).
- Parsed launch arguments with decline, and added `--help` and `--version` (#1318).
- Decoded SS3 application-cursor-key arrows and Home and End (#1322).
- Fixed the TUI open-file dialog hanging and being invisible when opened from the start page (#1321).
- Told the LSP server to stop when we stop waiting for it (#1315).

### 2026-09-05

- Added a Typewriter Scrolling setting (`display.typewriter_scrolling`, default off, plus a Text Display settings row and command-palette toggle): turning it on keeps the cursor's line at its centred row even while typing at the document's actual end, padding past it with blank rows, instead of falling back to the existing "show as much real content as fits" clamp. The clamp was silently overriding vertical centring during ordinary end-of-document typing -- the case #1204 was meant to cover -- and the mode had no config, command, or settings entry at all (#1293).
- Stopped a click on the floating cursor info bar from placing the caret in the hidden text behind it: the bar is derived per frame rather than stored, so the guard that keeps clicks out of a floating surface never saw it, and the bar sits exactly where the reader is working.
- Made Shift+Home and Shift+End select to the same place Home and End move to -- the cursor's own visual row under word wrap, rather than the whole logical line.
- Added Shift+PageUp and Shift+PageDown, which select a screenful of visual rows; the keys decoded with their modifier but had no binding at all, so they did nothing.
- Kept screen cells and buffer columns apart when grouping an animated run by colour, so a colour group after a wide glyph starts on the right cell and a surrogate pair is never split across two groups.
- Kept the terminal's cursor on the editing position in breathe mode, instead of parking it at the bottom of the screen on every frame that was not an idle cursor tick.

### 2026-09-04

- Property-tested the config format over generated settings, and fixed what it found: an explicit text-scale mode of "off" being overridden to "manual" by the multiplier, blur radius and background style never being written at all, and percentage settings coming back a floating-point hair away from what was saved.
- Applied broader config settings before the narrower ones that refine them, rather than in whatever order the key names happened to sort, which is what kept a motion preset from wiping the per-family settings saved alongside it.
- Moved the three config keys that were both a value and a path (`character.animation`, `ui.motion`, and each motion family's `animation`) onto leaves of their own, so none of them depends on being quoted to survive; the old spellings are still read.
- Measured the TUI's cell grid in display cells rather than characters, so the caret, word wrap, mouse hit-testing and cursor movement agree with the two cells a wide glyph is actually painted across.
- Widened Transport and Map Symbols and Symbols and Pictographs Extended-A to two cells, so a rocket or a plaster no longer takes one cell in the app's arithmetic and two on screen.
- Kept a terminal drag's selection when the mouse button is released, matching the Swing path, instead of collapsing it with a click synthesised from the release.
- Kept Home and End on the wrapped row the cursor is on, so End no longer leaves the caret at the far left of the row below and Home returns to the row's own start.
- Led the inert-in-TUI settings hints with their annotation, so it stays legible instead of being elided with the rest of a long hint.
- Moved PageUp and PageDown by a screenful of visual rows rather than logical lines, so a page through wrapped prose is a page of what is on screen, and left the viewport to follow the cursor at the effect boundary instead of the reducer scrolling on its own.
- Kept each render surface's previous-frame state against that surface rather than sharing one copy between all of them, and restored parallel test execution.
- Fixed a saved configuration with two or more cursor info bar segments writing a file that could not be read back, which silently reset every other setting to its default on the next launch.
- Refused to write a config file that cannot be parsed, so a formatting fault in one setting can no longer cost the user the rest of them.
- Persisted line numbers, gutter, word count, comment display mode, minimum pane width, command-runner key hints and the cursor-peek settings, none of which had a config key, and parsed `display.visual_line_navigation`, which had one but was never read.
- Kept an unreadable config file aside and said so on the start page, instead of a log line the TUI discards.
- Added a configurable mouse-wheel scroll distance (`input.wheel_scroll_lines`, default 3) and made the wheel scroll at all: both shells decoded wheel reports and dropped them.
- Repainted editor content on every damaged frame while the window sitter is active, so typed characters and their wrapped reflow appear immediately instead of trailing the cursor by the sitter's activity window.
- Anchored the vertical-navigation geometry window on the cursor's own visual row, so Up/Down and Home/End keep stepping by visual row deep inside a paragraph longer than a screenful instead of falling back to logical-line movement.
- Added a Visual Line Navigation toggle to the Text Display settings group, alongside the existing `display.visual_line_navigation` config key and command-palette toggle.
- Added a cell-level TUI behaviour suite driving real terminal sessions end to end (startup, editing, files, settings, unicode width, redraw, wrapped navigation, typing latency).
- Ran test suites serially, since the renderer's previous-frame state is keyed by pane id alone and concurrent painting suites overwrote each other's frame history.

### 2026-07-06

- Added a storage-location classifier that recognizes local paths, local `file:` URIs, and remote URI-backed document locations.
- Documented that remote storage is discoverable but not yet openable or saveable through the current local file IO.
- Blocked remote URI open/save-as workflow submissions before filesystem path parsing, keeping the modal open with a clear unsupported-storage status.
- Added parent breadcrumbs to nested settings search result rows in the command runner so preset settings are discoverable from search.
- Hardened Swing input shutdown observation tests so loaded Windows release jobs do not fail before idle streams can terminate.
- Changed the default window chrome to native OS chrome while keeping Serenity custom chrome available as an opt-in mode.
- Added release-cycle notes so the latest desktop release includes a human-readable changelog section alongside recent commits and downloadable assets.
- Kept stacked command-runner submenus contained inside the active editor content area in tiny viewports.
- Added a tested custom-chrome canvas fallback snapshot so editor layout receives post-title-bar viewport dimensions.
- Hid command-runner panel order controls unless multiple pinned panels share the same edge.
- Kept the selected theme-creator field inside the visible list window when editing near the end of the theme settings.
- Added an in-app UI outline thickness setting for panel and command-runner surface borders.
- Allowed pasted clipboard text to populate command-runner search and focused setting input rows.
- Made root settings search open matched submenus filtered to the matching nested setting row.
- Highlighted settings submenu breadcrumb ancestors and dimmed inactive command-runner panels while a child panel has focus.
- Preserved custom character animation duration and step settings across config reloads.
- Made quit-scope "Close anyway" discard the current dirty buffer before completing shutdown.
- Kept fast rendering active when text input arrives during a previous render phase shutdown, reducing cursor flicker.
- Restored maximized custom-chrome windows when title-bar dragging begins, allowing monitor-to-monitor drags to continue.
- Published visible cursor full frames atomically so cursorless base frames do not flash between overlay updates.
- Preserved rich-text inline formatting when editing inside formatted words.
- Matched custom-chrome window controls to platform placement and order on macOS versus Windows/Linux.
- Rendered Markdown preview images at device scale on Hi-DPI displays to avoid blurry split and inline-lens previews.
- Hid impossible panel action commands from settings when no panel is pinned on that edge.
- Clipped measured overlay text and carets to the framed content rectangle.
- Filled the full Markdown preview raster with the selected preview background for short documents.
- Split preset rename controls from preset actions in the command runner settings flow.
- Added a configurable command-runner reveal choreography setting backed by the semantic transition planner.
