# Design Language

Status: agreed direction from the December 2026 design workshop with the repo owner. Nothing here is implemented yet.
Setting names in this document are proposals unless they cite the default
config.

## Goal

Serenity should **get out of the way, but always be close to hand**: calm, focussed, serene and mature. Chrome is
hidden until wanted, summoned at the cursor, and docked at an edge only when the user chooses to keep it.

## Constraints this must honour

The visual effects Serenity once had were removed on purpose in October 2026, and this language is step 6 of that
plan ("design animations and effects from scratch, with performance in mind") [1].

- **Performance and usability come before visual flair.** The target is an older laptop on integrated graphics, and
  battery use counts as performance: nothing renders while idle [1].
- **Shadows, sheen, glass, blur and materials were removed** [2], then **every animation, the animation ticker and the
  motion settings** [3]. Their old config keys are listed as removed and must not be reused with a new meaning [4].
- **The compositor cannot attach blur, tint or shadow to a layer yet.** Every layer is painted straight into the shared
  frame; per-layer buffers are the seam for #1086, #1087 and #1091 [5].
- **The old animation system is not to be rebuilt.** It counted frames instead of time, committed state on every tick
  and repainted everything. The replacement is time-based motion sampled by the renderer, with damage limited to the
  moving layer's bounds, and it honours the operating system's reduce-motion setting [1].
- **The old frosted panel looked wrong** for stated reasons (a 1.5px blur, text fading with the panel, a stepped
  shadow). A rebuild blurs on the GPU with content fully opaque, and the CPU path uses no fake blur [1].

Every effect below is therefore optional, off the idle path, and has a solid, static fallback.

## Assemble your own

**Decided:** a visual change made for this language is a new default or preset value, never the removal of an option.
The looks described here choose the defaults; the look Serenity has today stays available as a setting, and users can
assemble presets of their own from the parts. A plain bug fix is the exception and adds no setting.

## Rendering: shared semantics, separate rendering

One set of roles and states; two renderers. The GUI draws pixel-level components. The TUI maps the same roles onto
cells and is not expected to imitate the GUI.

| GUI | TUI |
| --- | --- |
| Soft shadow under a floating surface | Border |
| Rounded corners | Box-drawing corners |
| Motion on presence changes | Instant |
| Translucent or frosted surface | Solid |
| Inline Markdown rendering | Styled source |

Today overlays and panels are row-based text surfaces in both renderers, which is the root of most of the rough
patches in the appendix.

## The three blocks

| Block | Owns | Exists today |
| --- | --- | --- |
| **Preset** | Everything except colour: layout, which chrome is hidden, shape, density, type, motion, materials, cursor-stack behaviour | `UiPreset`, with built-ins Writing, Documentation, Code, Compact and Review [6][7] |
| **Colour theme** | Colour only | `dark`, `light`, `high-contrast` [8]; a theme creator [9] |
| **Setup** | A named pairing of one preset and one theme | No |

- Blocks ship built in, and a user can copy, edit and save their own.
- A preset must not carry a theme. `UiPreset.themeName` and `Patch.Appearance.themeName` do so today [6]; that
  coupling moves to the setup.
- **Setups are switched by hand, with one command.** Nothing switches automatically by document kind. Automatic
  switching by prose or code may be added later as an opt-in; the design should not rule it out.
- The cursor-centric design below is the default. A preset can restore a conventional editor (permanent tab strip,
  status bar, side panels), as `ui.layout = conventional` does today [10].

## Presence

Every piece of chrome is in one of these states.

| State | Shown | Focus | Surface |
| --- | --- | --- | --- |
| **Hidden** | No | Editor | None |
| **Readout** | One quiet line after the cursor | Editor | No fill, no shadow |
| **Peek** | While its keys are held | Editor | Floating, translucent where supported |
| **Locked** | Until released | The stack | Floating, solid; the document dims |
| **Docked** | Until undocked | Editor, unless entered | At an edge anchor or on the cursor line |

This extends the existing summon chord: hold `Alt+Shift` and a letter to show an element, `Space` to lock it [10].
Two changes to today's behaviour:

1. A summoned element **floats over the document** and does not reserve a row or column. Only a docked panel reserves
   space.
2. **Lock gives the stack focus** (move between items, open one, dock one). Today lock only keeps the element shown.

### Spatial rule

**Above tells, below asks, edges keep.**

- Information about the cursor's position appears above the cursor's line or at its end.
- Anything the user types into appears below the cursor's line.
- Anything kept for longer than a glance lives at a window edge.

## The cursor stack

Shortcuts toggle items. Toggled items gather into a stack at the cursor.

- **At rest the stack is the readout:** a single line placed after the end of the cursor's line.
- **On peek it expands** into separate items, opening to the right of the cursor and to both sides of its line, which
  stays readable: where the cursor is and the type there go above it, problems and status below, as the spatial rule
  has it. Items appear in sequence, 45 ms apart in the gentle style and 30 ms in the snappy one.
- **Peeking is translucent; locked is solid.** The user glances through a peek and reads or acts on a solid surface.
- **From a locked stack an item can be docked** to an edge anchor or to the cursor line.

### The readout

- **Whether it shows is set by the preset.** Proposed: on in Code and Review, off in Writing, Documentation and
  Compact. The user can override it either way.
- **It appears after the cursor rests,** not on every move. The rest delay is configurable.
- **It shows one item, chosen by priority,** and folds the rest into a count (`Type mismatch: Int, expected Double ·
  +2`).

| Priority | Code | Prose |
| --- | --- | --- |
| 1 | Selection facts, while a selection exists | Selection count, while a selection exists |
| 2 | Problem on this line (error, then warning) | Enclosing heading |
| 3 | Type or signature of the symbol under the cursor | Spelling or grammar on this line |
| 4 | Enclosing function or type | |

- **Long lines:** when the cursor's line leaves no room, the readout falls back to an edge anchor. It never wraps onto
  the next line of text.

### Code peeks are stack items

Hover, completion and go-to-definition results are shown today as a floating surface above the cursor that dismisses
when the cursor moves, one at a time [11][12]. Diagnostics have their own list surface [13]. A second, unrelated
cursor system would collide with these, so there is one system:

1. **One occupant per slot.** The cursor has three slots: above the line, below the line, and the end of the line. A
   slot holds one thing at a time.
2. **Code peeks are the stack's items, not rivals to it.** A hover result is the Type item expanded. A definition
   preview is an item above the line. A problem's full message is the Problems item expanded.
3. **The readout yields.** It is hidden while any cursor-anchored surface is open: a code peek, completion, the
   contextual toolbar, the context menu, or a palette placed at the cursor.
4. **Nothing is shown twice.** The readout never repeats what an open item already shows.
5. **Typing wins.** Completion owns the slot below the line while it is open, and the rest delay keeps the readout
   away while the user types.
6. **Explicit beats ambient.** Anything the user asked for (a hover request, a palette) replaces anything that
   appeared by itself.

> Caution, here be imagine dragons: signature help has no request path in the code I read; only hover, completion,
> definition, references and rename do. Rule 2 assumes it would become a stack item when added.

## Docking

- **Edge anchors.** A locked item can be docked to an anchor along a window edge (corners and edge midpoints).
  Corner placement of floating surfaces already exists [14].
- **Cursor-line dock.** Small contextual items can be docked to the cursor line, where they form the readout.
- **Islands or flush.** A docked element is either an inset island with every corner rounded, or flush against the
  window. `ui.docked_corner_style` already offers `floating` and `flush` [15].
- **What reserves space.** A docked panel with a list (outline, problems, explorer) reserves its own space. A small
  docked item (status, tabs) sits over the document.

**Decided:** islands throughout are the default, for small items and for list panels alike. Flush blocks remain
available through `ui.docked_corner_style = flush` [15]. A window with nothing docked keeps no margin.

## The command palette

- **Slim and wide by default.** It opens as a single search bar at the palette's usual width. Results appear beneath
  only once the user types.
- **Hide with the palette key.** The palette key is `Ctrl+P` (`Cmd+P` on macOS) [20]. Pressed while the palette is
  open, it collapses the palette to a small chip that keeps the query and results, so the content beneath can be
  checked; pressed again, it restores them. `Esc` closes the palette and discards the query. Settings hides and shows
  the same way.
- **Placement is configurable:** a fixed spot or at the cursor. `ui.command_runner.cursor_peek.placement` is the
  existing prototype of cursor placement [16].
- **Inline variant, as an option.** The entry field sits exactly where the cursor is, on the cursor's own line and
  starting at the caret, drawn over the rest of that line. Results are one line each, beneath it, with no
  descriptions. Nothing in the document moves.

This supersedes neither #2570 item 8 nor #2577; it is the visual and behavioural target those issues should be
reconciled with.

### One header with Settings

**Decided:** the palette and Settings share one header, and what is typed comes first. The field is the top row, larger
than the rows below and with the count of results at its right; no title or heading stands above it. In Settings the path
is a second row under it (`Settings › Look`), its last part bold in the accent colour. What is typed, and where it is
typed, are never muted. The path above the field, as it was, and both on one row are the other options.

**Decided:** the palette's corners are rounded, and the selected row is highlighted across its whole width, from edge to
edge. A highlight set in from the edges is the other option.

**Decided:** the bar style of the palette is this same field row on its own, in the same rounded panel.

The look is the palette on the "Serenity visual directions" canvas: a hairline beneath the field and above the key
hints, small section headings in capitals, matched letters underlined. Nothing needs a new colour. On a terminal the
order is the same, in whole cells and at one text size.

A search result has its name as the title and its path as the muted line beneath. Keys read as the menus have them
(`Ctrl+G`). Settings opens where the palette was and shrinks to its results, as the palette does.

### Experimental settings

**Decided:** unfinished features, and those slow on some machines, have a section of their own, `Experimental`, last in
Settings. Each is off until it is turned on. Animation on windows drawn by the CPU, the opening zoom and the cursor peek
belong there.

## The context menu

**Decided:**

- **Short by default.** It lists what applies at the place clicked, with the rest in submenus. The full list in one
  column is the other option (`ui.context_menu.contents`).
- **What does not apply is left out,** except Copy and Cut, which show disabled while nothing is selected. Their keys
  still take the line.
- **No title and no count.** Every row that has a key shows it.
- **Three spelling suggestions,** with any others in a submenu.
- **Its corner is at the pointer.** It takes at most 60% of the window's height and then scrolls, with a muted arrow row
  at each end that has more.

## Components

Surfaces are not designed one by one. Every surface is composed from one set of components, so a surface that has not
been designed yet is specified by listing its parts.

### The set

| Component | Purpose | Notes |
| --- | --- | --- |
| **Surface** | The container of everything floating or docked | Takes its elevation, radius and material from its presence state |
| **Field** | One line of text entry: prompt, find, rename, a setting's value | Prompt glyph, text, optional trailing count or control |
| **Section heading** | Names a group of rows | Small label type; never selectable |
| **Row** | One selectable item | One-line or two-line (see Rules); right-aligned state or key caps |
| **Tree row** | A row with depth | A row plus indent and a disclosure control |
| **Key cap** | Shows a key | Never a button |
| **Chip** | A short, quiet readout or a collapsed surface | The cursor readout and the hidden palette are chips |
| **Button** | One action | Text, or icon with a text label available to assistive technology |
| **Toggle, checkbox, segmented control** | A setting's value | Drawn in the GUI; glyphs in the TUI |
| **Tab** | One of several documents or views | |
| **Divider** | Separates regions inside a surface | One hairline; never doubled with a border |
| **Footer** | Key hints and counts for the surface | Muted; optional |
| **Scrollbar** | Position in a list or document | Thin; visible on scroll or hover |
| **Notice** | A message that needs no answer | Carries a status colour and an optional action |
| **Empty state** | What a list says when it has nothing | One muted line; never a blank surface |

The existing widgets (`Controls`, `Dropdown`, `SelectableList`, `MultiSelectList`, `TextField`, `TreeView`,
`Progress`) are the starting point [21].

### States

Every interactive component has the same states, drawn the same way everywhere: **rest, hover, pressed, selected,
focused, disabled**. Hover, pressed and disabled colours exist today [22]. Selected and focused are different roles
and never share a colour (see Tokens). Focus is always visible without relying on colour alone.

### Rules

1. **Two row types.** A one-line row holds a title; a two-line row holds a title with its description beneath, and
   takes the full width for both. Each type has one height per density. A list anywhere in the app uses one of them or
   Tree row, and no surface defines its own. The command palette and Settings use two-line rows by default and one-line
   rows, with the description beside the title, at Compact density. Outlines, completion and menus use one-line rows.
   **Decided:** a two-line row shows its description only while it is selected; under every row is the other option.
   Pointing at a row never moves the rows. **Decided:** a row's height follows the interface font and the density.
2. **One order.** Inside a surface the parts run field, section heading, rows, footer.
3. **No surface-specific colours.** A component reads theme roles only.
4. **Text never truncates silently.** A title that does not fit ends in an ellipsis and is available in full on focus.
5. **Density changes spacing, not structure.**
6. **A new surface needs no new component** unless this table is extended first.

### Surfaces as compositions

| Surface | Composition |
| --- | --- |
| Command palette | Surface, field, section headings, rows, footer |
| Find and replace | Surface, two fields, buttons, a chip for the match count |
| Explorer | Surface, section heading, tree rows, empty state |
| Outline | Surface, section heading, tree rows |
| Diagnostics | Surface, section headings by file, rows with a status colour |
| Settings | Surface, field for search, section headings, rows whose trailing part is a toggle, segmented control or field |
| Context menu | Surface, grouped rows with dividers, key caps |
| Shortcuts help | Surface, section headings, rows with key caps |
| Tab strip | Surface, tabs |
| Status | Surface, chips |
| Cursor stack | Chips at rest; surfaces with one row each when expanded |
| Start page | Section headings, rows, key caps; no surface |
| Notices | Surface, notice |

## Tokens

- **Colour roles are separate.** `accent`, `focus`, `activePane` and `selection` are aliases of other roles today, so
  one colour marks the selected row, the pane header, the active tab and the find field [17]. A theme sets each
  independently: text, muted text, surface, raised surface, line, accent, focus, selection, active pane, and the
  status colours.
- **Elevation has three levels:** flat (the document and docked, flush chrome), raised (docked islands), floating
  (summoned surfaces). Only floating casts a shadow.
- **Radius is a scale** derived from `ui.corner_radius` [15] through `CornerRounding` [18]: small for key caps and
  chips, medium for rows and islands, large for floating surfaces.
- **Spacing** uses the existing em-based scale and density [19].
- **Type** has a fixed scale of roles (document, UI, small label, code), with the families chosen by the preset.

## Motion

Motion is subtle and polished, and it must not cost the performance work anything. It is designed around the
constraints at the top of this document.

### What moves

Presence changes move by default. The document itself moves only through the two effects described below, the
document settle and the character reveal, and each can be turned off.

| Transition | Motion |
| --- | --- |
| A surface appears | Fades in and settles into its resting place |
| A surface disappears | Fades out over a shorter time, with half the travel |
| The cursor stack expands or collapses | Items fade and travel in sequence, at the stack stagger below |
| A surface hides to a chip, or returns | Fades and scales slightly toward the chip |
| An item docks or undocks | Moves from its old place to its new one |
| Peek becomes locked | Surface opacity and the document dim cross-fade |
| The theme or setup changes | Optional cross-fade; off by default |

### Timing

There are two styles. **Gentle is the default**: a fade and a soft settle into place. Snappy is the option.

| | Gentle | Snappy |
| --- | --- | --- |
| Appear | about 290 ms | 180 ms |
| Disappear | about 190 ms | 120 ms |
| Dock or undock | about 420 ms | 260 ms |
| Travel | 14 px, with a slight scale-up | 8 px |
| Easing | Long, soft settle | Quick stop |
| Stack stagger | 45 ms | 30 ms |

- **The fade is faster than the travel.** A surface is fully visible in roughly the first third of its travel and
  spends the rest settling into place, so its text is readable while it is still moving.
- **Entry has a direction.** A surface comes from the side it belongs to: a docked item from its edge, later content
  from the right or below, earlier content from the left or above.
- **No bounce and no overshoot** in either style.
- **Interruptible.** A transition reversed midway continues from where it is, not from the start.

### Document settle

The body of a document fades in and settles into place when the view changes to content that was not on screen.

| Occasion | Direction | Default |
| --- | --- | --- |
| A document opens | Rises from below | On |
| The view changes to another document, tab or page | Later content from the right, earlier from the left | On |
| The view jumps within a document (go to line, heading, search result) | From the direction of the jump | On |
| Continuous scrolling brings text into view | From the direction of travel | Off |

- **Timing:** the fade takes about 300 ms and the travel about 720 ms, over about 12 px vertically or 24 px
  horizontally. A pace setting scales both.
- **Chunking:** off (the whole body moves as one), by paragraph (each follows the last by about 90 ms), or by line
  (about 45 ms). **By paragraph is the default.**
- **Headings lead.** A heading starts about 110 ms before the body beneath it, in every chunking mode.
- **No clipping edge.** Entering text is never cut off at the edge of its column while it travels.
- **Each occasion is a separate setting,** so scrolling can be on while page changes are off, or the reverse.
- **Continuous scrolling is the costly case.** It adds work to every scroll frame and fades text in where the reader
  is looking, so it stays off unless chosen.
- **By line is the costly chunking.** A page change moves every visible line separately instead of five or six
  paragraphs, so it ships only after it has been measured.

### Character reveal

A typed character's colour fades from the background colour to its text colour. Serenity had this effect before the
strip-out, where it did work on every edit even when switched off [3][1]; it returns only under these conditions:

1. **Set by the preset.** Off in the code presets (Code, Compact, Review). On, at the snappy timing of about 220 ms,
   in the prose presets (Writing, Documentation). The gentle timing of about 420 ms is an option.
2. **Free when off.** The edit path does no work for it unless it is on.
3. **Colour only.** The glyph is laid out once and only its colour changes; no text is measured again.
4. **Bounded.** Only the most recently typed characters are ever in flight, and damage covers only their cells.
5. **Typing never waits.** The character is committed at once; the reveal is presentation only.
6. **Benchmarked.** It ships only if the typing benchmark does not regress with it on.

It applies to typed characters only, not to pasted text, undo, or text that scrolls into view.

### Performance rules

1. **Presentation only.** State changes commit at once. A transition is a runtime-only presentation value, never
   part of application state, and input never waits for one [1].
2. **Time-based and sampled at paint.** The renderer asks each transition for its value at the current time. There is
   no tick and no state commit per frame [1].
3. **Nothing runs at rest.** Frames are requested only while a transition is active. An idle window schedules no
   work.
4. **Only opacity and transform.** A transition changes the alpha, position or scale of an already-painted layer. It
   never causes layout, text measurement or a repaint of the layer's content.
5. **Damage is bounded.** A frame of a transition damages only the union of the layer's old and new bounds [1].
6. **Late frames are dropped, not queued.** A transition that misses its budget shows its end state.
7. **The document is animated only by the document settle and the character reveal.** Caret movement and smooth
   scrolling are outside this section and are separate proposals [1].
8. **It must be measured.** No effect ships without the analysis in the next section.

### Performance impact analysis

Every effect in this document is delivered with a measured account of what it costs. Looking better is never a
reason to accept running slower.

1. **Baseline first.** Before any effect is built, the current figures are recorded on the target laptop and in CI:
   typing latency, scroll frame time, time to first frame, idle wake-ups, memory footprint and allocation rate. The
   benchmark suite, the regression gate and the frame-timing log already exist [23].
2. **Three measurements per effect:** the baseline, the build with the effect off, and the build with it on.
3. **Off must equal the baseline.** An effect that costs anything when switched off is not merged. This is the fault
   the old character reveal had [1].
4. **On has a budget.** Each effect states its allowed cost on each figure before it is built, and is measured
   against that figure. Typing latency and idle wake-ups have a budget of zero.
5. **Measured where it matters.** Figures come from the integrated-graphics laptop at 2× scale and on battery, not
   only from CI [1].
6. **New benchmarks land with the effect:** one row for each transition while it runs, and one for the worst case
   (a page change chunked by line on a full window, continuous scrolling with the settle on).
7. **Degrade, do not stutter.** An effect that misses its frame budget at run time shows its end state, and repeated
   misses switch that effect to reduced for the session.
8. **The analysis is written down** in the pull request that adds the effect: the three measurements, the budget and
   the verdict.

### Order of delivery

1. **Fades first.** Layer alpha is the one compositing parameter that exists today [5], so opacity-only appear and
   disappear can be built before anything else.
2. **Travel, scale and docking moves** need a layer to own its own buffer, which is the same seam as blur and shadows
   [5].

> Caution, here be imagine dragons: that fades are cheap with today's compositor is an inference from the layer
> model's description, not a measurement. It needs a spike on the target laptop before it is relied on.

### Settings

- **Style:** gentle or snappy.
- **Level:** off, reduced (fades only, no travel), or full. The operating system's reduce-motion setting selects
  reduced or off [1].
- **Speed:** a multiplier on every duration.
- **Character reveal:** on or off, with its own timing.
- **Document settle:** each occasion on or off; chunking off, by paragraph or by line; pace; distance.
- **Everything off.** One setting turns off every effect in this section at once, and each effect can also be turned
  off by itself.
- **Per transition:** each row of the table above can be turned off.
- The preset carries these. `motion.*` and `ui.motion.*` are removed keys and cannot be reused [4]; a new namespace
  such as `ui.transitions.*` is proposed.
- The TUI does not animate.

## Materials

- **Solid is the default** for every surface.
- **Translucent peek and frosted floating surfaces are optional,** GPU only, with content fully opaque over the
  material [1]. Without GPU blur the surface is solid; there is no approximated blur.
- **Shadows** are soft and apply to floating surfaces only. They need per-layer buffers first [5].
- **Sound** is deferred.

## Colour themes

A theme carries colour only, in a light and a dark form where both make sense. Three looks were mocked and all three
are wanted as built-ins:

| Theme | Character |
| --- | --- |
| **Paper** | Light, writer-first, navy accent |
| **Harbour** | Dark navy, an evolution of the current dark theme, teal structure with an amber caret |
| **Graphite** | Neutral dark, code-first, warm accent |

**Decided:** eight built-in themes. Paper, Harbour and Graphite each ship in a light and a dark form, plus
high-contrast light and high-contrast dark. Every theme sets every colour role and is contrast-checked.

## Appendix: rough patches found in the shipped app

Found by driving the 20 December 2026 nightly (GUI, dark and light, and the TUI). Not covered: explorer, diagnostics,
notices, modals, high-contrast, HiDPI.

1. One teal marks the selected row, the pane header, the active tab and the find field.
2. Controls (checkboxes, toggles, close buttons) are text glyphs.
3. Lists use three different row geometries.
4. Command palette titles are truncated.
5. Settings rows are double-spaced, with orphaned dim labels.
6. The context menu is 22 flat items; the shortcuts help is ungrouped.
7. The pane header is loud, and the file name appears in four places.
8. The gutter has a thick stripe, and text starts flush at the left edge.
9. The start page is sparse; panel titles are inconsistent.
10. The Markdown preview paints boxes behind lines.
11. Syntax highlighting is off by default; when on, a whole Scala file rendered muted and italic in both renderers.
    The cause was not traced.

## References

- [1] Issue #1812, "Performance handover: state, plan and next steps (#1798)"
- [2] Pull request #1811, "Remove panel shadows, sheen, rounded corners, glass and blur"
- [3] Pull request #1815, "Remove all animations, the animation ticker and motion configuration"
- [4] `src/main/scala/com/serenity/config/RemovedConfigKeys.scala`
- [5] `src/main/scala/com/serenity/ui/renderer/LayerCompositor.scala`
- [6] `src/main/scala/com/serenity/ui/presets/UiPreset.scala`
- [7] `src/main/scala/com/serenity/ui/presets/BuiltInUiPresets.scala`
- [8] `src/main/resources/themes/`
- [9] `src/main/scala/com/serenity/ui/theme/config/ThemeCreatorState.scala`
- [10] `docs/user/layout.md`
- [11] `src/main/scala/com/serenity/state/reducers/SystemEventReducer.scala`
- [12] `src/main/scala/com/serenity/state/reducers/PeekStateReducer.scala`
- [13] `src/main/scala/com/serenity/state/models/UiSurface.scala`
- [14] `src/main/scala/com/serenity/state/models/SurfacePlacement.scala`
- [15] `docs/default-config.conf` (`ui.corner_radius`, `ui.docked_corner_style`)
- [16] `docs/default-config.conf` (`ui.command_runner.cursor_peek.*`)
- [17] `src/main/scala/com/serenity/ui/theme/Theme.scala`
- [18] `src/main/scala/com/serenity/ui/layout/CornerRounding.scala`
- [19] `src/main/scala/com/serenity/ui/layout/SpacingScale.scala`
- [20] `docs/user/keyboard.md`
- [21] `src/main/scala/com/serenity/ui/widget/`
- [22] `src/main/scala/com/serenity/ui/theme/InteractionStates.scala`
- [23] `docs/performance-benchmarks.md`
