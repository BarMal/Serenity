package com.serenity.config

import scala.jdk.CollectionConverters.*

import com.typesafe.config.ConfigFactory

/** The configuration file's layout: what order the settings appear in, and what the comments around them say.
  *
  * What each setting is called and how its value converts lives in [[ConfigRegistry]] and [[ConfigGroups]]; this file
  * only decides where it goes on the page and what it says about it. That split is the point -- a setting used to be
  * able to exist in the parser and not here, and a reader has no way to notice a line that was never written. Now the
  * layout names fields, a field it does not name fails [[missingFromLayout]], and the writer cannot silently drop one.
  *
  * Every field carries its own description, written as a comment above it in `config.conf` and as its row in the
  * generated settings reference ([[ConfigReference]]), so a key cannot be added without saying what it does (#2029). A
  * [[Entry.Comment]] is section text: context that holds for every setting under it.
  *
  * The comments and ordering are authored rather than generated because the config library's renderer would restructure
  * this file: it nests dotted keys into blocks (`editor { cursor { mode = ... } }`), sorts them alphabetically, losing
  * the grouping [[Entry.Comment]] and [[Entry.Blank]] exist to express, and quotes every key containing an underscore
  * (`"info_bar"`). It renders authored comments perfectly well -- `setComments(true)` with `setOriginComments(false)`
  * emits them without the library's own provenance lines -- so comments are not the reason; layout is. This is a file
  * people open and edit.
  */
object ConfigFileFormat:

  enum Entry:
    case Comment(text: String)
    case Blank
    case Field(key: String, doc: String)

    /** Settings whose keys depend on the config, such as one per language server or per changed binding. `keys` names
      * them as the reference shows them; `keyDoc` describes one key the group writes when it has its own description.
      */
    case Group(
        keys: String,
        doc: String,
        settings: (AppConfig, String) => List[(String, HoconValue)],
        keyDoc: String => Option[String] = _ => None
    )

  /** One line of the file: section text, or a setting with the description written above it. */
  private[config] enum Line:
    case Text(text: String)
    case Setting(key: String, value: HoconValue, doc: List[String])

  /** `osName` picks the platform defaults that hotkeys are compared against, so the file holds only what differs.
    * `omitting` names settings left out, with their descriptions: the chrome a layout supplies is not worth writing.
    */
  def render(config: AppConfig, osName: String = HotkeyOverrides.runningOs, omitting: Set[String] = Set.empty): String =
    lines(config, osName)
      .flatMap {
        case Line.Text(text)                                   => List(text)
        case Line.Setting(key, _, _) if omitting.contains(key) => Nil
        case Line.Setting(key, value, doc)                     => doc.map(comment) :+ s"$key = ${value.rendered}"
      }
      .mkString("", "\n", "\n")

  /** Every setting [[render]] would write, in the order it writes them. */
  def settings(config: AppConfig, osName: String = HotkeyOverrides.runningOs): List[(String, HoconValue)] =
    lines(config, osName).collect { case Line.Setting(key, value, _) => key -> value }

  /** What a field says it does, for a key the layout names. */
  def docFor(key: String): Option[String] =
    layout.collectFirst { case Entry.Field(`key`, doc) => doc }

  /** Each group's keys, as the reference names them, with what the group holds. */
  def groupDocs: List[(String, String)] =
    layout.collect { case Entry.Group(keys, doc, _, _) => keys -> doc }

  /** The layout as written: the generated settings reference reads the same entries the file is written from. */
  private[config] def entries: List[Entry] = layout

  /** The settings [[render]] would emit that reading the file back would not return, empty when there are none.
    *
    * A key at a path that also has children (`editor.cursor` alongside `editor.cursor.mode`) is not an error to the
    * library -- the later assignment simply replaces the earlier value with an object -- so assembling the settings
    * into a `Config` and counting what survives is what reveals it. A duplicated key shows up the same way.
    */
  def unwritableSettings(config: AppConfig, osName: String = HotkeyOverrides.runningOs): List[String] =
    val pairs     = settings(config, osName).map((key, value) => key -> value.config)
    val assembled = pairs.foldLeft(ConfigFactory.empty()) { case (acc, (key, value)) => acc.withValue(key, value) }
    if assembled.entrySet().size == pairs.size then Nil
    else
      val surviving = assembled.entrySet().asScala.map(_.getKey).toSet
      pairs.map(_._1).filterNot(surviving.contains).distinct

  /** Registered settings this layout would never write. Empty is the only acceptable answer; a test says so. */
  def missingFromLayout: List[String] =
    val laidOut = layout.collect { case Entry.Field(key, _) => key }.toSet
    ConfigRegistry.writtenKeys.filterNot(laidOut.contains)

  /** Keys the layout names that no longer exist. Also empty, also checked. */
  def unknownInLayout: List[String] =
    layout.collect { case Entry.Field(key, _) if ConfigRegistry.find(key).isEmpty => key }

  /** An automatic text scale is the current screen's, so it is not the file's to keep. */
  private[config] def written(running: AppConfig): AppConfig =
    running.withFontConfig(running.editorConfig.fontConfig.resolvedTextScale)

  private[config] def lines(running: AppConfig, osName: String): List[Line] =
    val config = written(running)
    layout.flatMap {
      case Entry.Comment(text) => wrapped(text).map(line => Line.Text(comment(line)))
      case Entry.Blank         => List(Line.Text(""))
      case Entry.Group(_, doc, settings, keyDoc) =>
        wrapped(doc).map(text => Line.Text(comment(text))) ++
          settings(config, osName).map((key, value) => Line.Setting(key, value, keyDoc(key).toList.flatMap(wrapped)))
      case Entry.Field(key, doc) =>
        ConfigRegistry.find(key).toList.map { configField =>
          val (name, value) = configField.setting(config)
          Line.Setting(name, value, wrapped(doc))
        }
    }

  private val CommentWidth = 116

  private def comment(text: String): String = if text.isEmpty then "#" else s"# $text"

  /** A description as comment lines no wider than the file's other comments. */
  private[config] def wrapped(text: String): List[String] =
    text
      .split(' ')
      .toList
      .filter(_.nonEmpty)
      .foldLeft(List.empty[String]) {
        case (Nil, word)                                                                 => List(word)
        case (current :: done, word) if current.length + 1 + word.length <= CommentWidth => s"$current $word" :: done
        case (lines, word)                                                               => word :: lines
      }
      .reverse

  private def field(key: String, doc: String): Entry = Entry.Field(key, doc)
  private def section(text: String): Entry           = Entry.Comment(text)
  private def blank: Entry                           = Entry.Blank

  private def group(keys: String, doc: String)(settings: AppConfig => List[(String, HoconValue)]): Entry =
    Entry.Group(keys, doc, (config, _) => settings(config))

  private def platformGroup(keys: String, doc: String)(
    settings: (AppConfig, String) => List[(String, HoconValue)]
  ): Entry = Entry.Group(keys, doc, settings)

  private val headingAttributes: List[(String, Int => String)] = List(
    "size"         -> (level => s"Size of a level $level heading, as a multiple of the body size (1-8)"),
    "bold"         -> (level => s"Whether a level $level heading is bold"),
    "italic"       -> (level => s"Whether a level $level heading is italic"),
    "family"       -> (level => s"Font family of a level $level heading; auto uses the body's font"),
    "colour"       -> (level => s"Colour of a level $level heading"),
    "align"        -> (level => s"Alignment of a level $level heading"),
    "space_before" -> (level => s"Room above a level $level heading, in em of its own size (0-8)"),
    "space_after"  -> (level => s"Room below a level $level heading, in em of its own size (0-8)"),
    "underline"    -> (level => s"Whether a level $level heading is underlined"),
    "rule"         -> (level => s"Whether a line is drawn under a level $level heading")
  )

  private def headingLevel(level: Int): List[Entry] =
    headingAttributes.map((attribute, doc) => field(s"headings.h$level.$attribute", doc(level)))

  private val keymapDocs: Map[String, String] = Map(
    "keymap.editor.page_down"              -> "Key that moves the cursor down a page in the editor",
    "keymap.editor.extend_selection_left"  -> "Key that extends the selection one character left",
    "keymap.editor.extend_selection_right" -> "Key that extends the selection one character right",
    "keymap.editor.extend_selection_up"    -> "Key that extends the selection one line up",
    "keymap.editor.extend_selection_down"  -> "Key that extends the selection one line down",
    "keymap.command_runner.submit"         -> "Key that runs the selected command in the command runner",
    "keymap.modal.dismiss"                 -> "Key that closes a dialog"
  )

  private val layout: List[Entry] = List(
    section("Serenity Editor Configuration"),
    group("config.version", "The format version of this file; Serenity writes it and upgrades older files")(_ =>
      List("config.version" -> HoconValue.number(ConfigVersion.Current.value))
    ),
    blank,
    section("Workspace"),
    field(
      "workspace.mode",
      "code or prose. Filters which settings are shown, and gates code-only tooling: language servers and project " +
        "build, run, test and debug"
    ),
    field("workspace.show_all_settings", "Show every setting, whatever workspace.mode filters out"),
    field(
      "workspace.minimum_pane_width",
      "The narrowest a pane's text may be, in cells, before its gutters and line numbers are added; a dock stops " +
        "growing when the panes beside it are down to this"
    ),
    blank,
    field(
      "startup.on_launch",
      "What Serenity opens to when it starts without a file: start-page, or last-session to open the last session " +
        "directly (the start page, saying why, when there is none)"
    ),
    blank,
    field(
      "files.auto_save",
      "Write a file's unsaved changes to the file itself: off, after-delay, on-focus-change (switching buffers or " +
        "leaving the window) or on-window-change (leaving the window)"
    ),
    field(
      "files.auto_save_delay_ms",
      "Milliseconds after the last edit that after-delay waits before saving (at least 100)"
    ),
    blank,
    section("Editor: what the text area shows"),
    field("editor.syntax_highlighting", "Colour code by its syntax"),
    field(
      "editor.smart_punctuation",
      "In prose, turn straight quotes, double hyphens and three periods into curly quotes, dashes and an ellipsis as " +
        "you type"
    ),
    section(
      "Large files: a file above warn_above_chars opens with a warning; above tooling_off_above_chars (while " +
        "optimizations is on) it also goes without language servers and spell check"
    ),
    field(
      "editor.large_file.optimizations",
      "Turn language servers and spell check off for files above tooling_off_above_chars"
    ),
    field("editor.large_file.warn_above_chars", "Size, in characters, above which a file opens with a warning"),
    field(
      "editor.large_file.tooling_off_above_chars",
      "Size, in characters, above which a file opens without language servers and spell check"
    ),
    field("editor.tab_size", "Width of a tab, in cells"),
    field("editor.insert_spaces", "Whether Tab inserts spaces (true) or a tab character (false)"),
    field("editor.word_wrap", "Wrap long lines at the wrap column instead of scrolling sideways"),
    field(
      "editor.scrollbar",
      "A scrollbar in each editor pane: a thin overlay in the window, the last column in a terminal"
    ),
    field("editor.tab_strip", "The tab strip: auto shows it once two or more files are open, off never does"),
    field(
      "editor.tab_max_width",
      "The widest a tab in the tab strip may be, in cells (8 to 60; a value outside the range is clamped and reported)"
    ),
    field(
      "editor.visual_line_navigation",
      "Up and Down move the cursor by wrapped rows on screen rather than by lines"
    ),
    field(
      "editor.typewriter_scrolling",
      "Keep the cursor's line vertically centred (typewriter scrolling), padding past the document's end"
    ),
    field(
      "editor.cursor.offscreen_surfaces",
      "A popup opened with the cursor scrolled out of view: reveal-cursor scrolls back to it, summon-cursor moves it " +
        "to the middle of the view, clamp leaves both and pins the popup to the view's edge"
    ),
    field(
      "notices.placement",
      "Where notices appear: a strip across the top or the bottom of the window. A question pushes the text aside " +
        "and waits for an answer; an info or warning overlays the text and leaves by itself"
    ),
    field(
      "notices.tint",
      "How strongly the notice strip is tinted by its level, from the theme's own colours: off, subtle or strong"
    ),
    field("notices.accent_bar", "A bar in the notice level's colour down the notice strip's left edge"),
    field("ui.context_menu.dividers", "A thin line between the groups of the context menu; a terminal shows none"),
    field(
      "editor.wrap_column",
      "Where a line wraps inside the text area, in every mode: edge, a count of cells (80) or of the prose font's ch " +
        "(66ch). With auto gutters a set column is centred. In column mode it is one column's width"
    ),
    section(
      "Column mode: an e-reader-style layout of as many columns as fit the wrap column plus the gap between them. " +
        "Only takes effect while word wrap is also on"
    ),
    field("editor.column_mode", "Lay the text out in columns"),
    field("editor.column_gap", "Cells between two columns"),
    field("editor.column_count", "How many columns: auto fits as many as the width allows, or a number"),
    field("editor.line_numbers", "Show line numbers"),
    field("editor.line_number_side", "Which side line numbers go on: left, right or both"),
    field("editor.line_number_margin_left", "Cells between the panel's left edge and the line numbers"),
    field("editor.line_number_margin_right", "Cells between the panel's right edge and the line numbers"),
    field("editor.line_number_padding", "Cells between the line numbers and the text"),
    field("editor.comments", "Where document comments are shown: floating, margin or off"),
    field("editor.pane_headers", "Show a header with the file's name above each editor pane"),
    field("editor.focused_text_body", "Dim every paragraph but the one the cursor is in"),
    field("editor.contextual_toolbar", "Show a toolbar of formatting controls for the current document"),
    field(
      "editor.contextual_toolbar_mode",
      "How the toolbar's controls are shown: icon-only, text-only or icon-and-text"
    ),
    field("editor.wheel_scroll_lines", "Lines one mouse-wheel notch scrolls"),
    field(
      "editor.clipboard.primary_selection",
      "On Linux, selecting text copies it to the primary selection and a middle click pastes it there"
    ),
    field(
      "explorer.open_mode",
      "Opening a file from the explorer: double-click, single-click, or preview (a single click opens a temporary " +
        "tab the next one replaces)"
    ),
    field("editor.cursor.mode", "Whether the cursor blinks or stays steady"),
    field("editor.cursor.active_color", "Cursor colour in the focused pane, as #RRGGBB; empty uses the theme's"),
    field("editor.cursor.inactive_color", "Cursor colour in other panes, as #RRGGBB; empty uses the theme's"),
    field(
      "editor.cursor.blink_timeout_ms",
      "Milliseconds the cursor blinks without input before it holds solid; 0 blinks for as long as it is focused"
    ),
    field("editor.markdown_view", "How Markdown is shown: source, split-preview, live-preview or read"),
    field(
      "document.markdown_live_in_terminal",
      "In a terminal, live preview also hides Markdown markers off the cursor's line"
    ),
    field("editor.default_document_mode", "Mode for new buffers: plain-text, markdown or rich-text"),
    field("document.word_goal", "Word-count goal for the active document; auto means no goal is set"),
    field(
      "document.comment_author",
      "Name new comments and replies are written under; auto uses the operating system's user name"
    ),
    field(
      "document.drop_caps_enabled",
      "Render a drop-cap paragraph's first character as a large glyph several lines tall"
    ),
    field(
      "document.drop_cap_gap",
      "Room between the ink of a drop cap's glyph and the text beside it, in em of the body font (0-2)"
    ),
    field(
      "document.drop_cap_colour",
      "Drop cap colour: text, heading (what headings.colour gives a level 1 heading), accent or #RRGGBB"
    ),
    field(
      "document.chapter_ghosts",
      "Show a chapter note's overview, faded, under an empty chapter when a session starts"
    ),
    field(
      "document.analysis_debounce_ms",
      "Milliseconds edits must pause before spell check analyses the document again"
    ),
    field("document.outline_debounce_ms", "Milliseconds edits must pause before the outline is parsed again"),
    section("Text area insets, as percentages of the central workspace"),
    field("editor.text_area.left", "Inset from the workspace's left edge"),
    field("editor.text_area.right", "Inset from the workspace's right edge"),
    field("editor.text_area.top", "Inset from the workspace's top edge"),
    field("editor.text_area.bottom", "Inset from the workspace's bottom edge"),
    blank,
    section("Status line. Colour and alpha overrides left empty or auto use the active theme's panel colours"),
    field(
      "status.segments",
      "What the status line shows, as comma-separated segments (position, title, language, mode, word_count, " +
        "char_count, reading_time), or off"
    ),
    field(
      "status.placement",
      "pinned (a row under the workspace), floating (a quiet row that follows the cursor) or off"
    ),
    field("status.foreground_color", "Status line text colour, as #RRGGBB"),
    field("status.background_color", "Status line background colour, as #RRGGBB"),
    field("status.background_alpha", "Status line background opacity, 0.0 to 1.0"),
    blank,
    section("Typography: the prose font is for documents, the code font for code, the UI font for the interface"),
    field("typography.prose.family", "Prose font family"),
    field("typography.code.family", "Code font family"),
    field("typography.ui.family", "UI font family"),
    field("typography.prose.size", "Prose font size, in points (8-48)"),
    field("typography.code.size", "Code font size, in points (8-48)"),
    field("typography.ui.size", "UI font size, in points (8-48)"),
    field(
      "typography.previous_sizes",
      "The prose, code and UI sizes from before the last size change, for Undo Last Size Change, or off"
    ),
    field("typography.prose.ligatures", "Join character pairs the prose font has ligatures for"),
    field("typography.code.ligatures", "Join character pairs the code font has ligatures for"),
    field("typography.ui.ligatures", "Join character pairs the UI font has ligatures for"),
    field(
      "typography.fallback.families",
      "Fonts tried, in order, for characters the code, prose or UI font has no glyph for (CJK, Arabic, symbols); the " +
        "system's own fonts follow. Family names, e.g. [\"Noto Sans CJK JP\"]"
    ),
    field("typography.scale.mode", "How all text adapts to the display: auto or manual (uses scale.factor)"),
    field("typography.scale.factor", "The text scale manual mode uses (0.5-4.0)"),
    blank,
    section("Export and print typography, separate from the screen; auto takes the preset's value"),
    field("export.typography.preset", "The manuscript format exports start from: smf-courier"),
    field("export.typography.paper", "Paper size: letter or a4"),
    field("export.typography.font_size", "Font size, in points"),
    field("export.typography.line_spacing", "Line spacing, as a multiple of the font size"),
    field("export.typography.margin", "Page margin, in points"),
    field("export.typography.first_line_indent", "Indent of a paragraph's first line, in points"),
    blank,
    section(
      "Headings: every setting is auto (the default look) unless set. Bold, italic, underline and rule take auto, " +
        "true or false; align takes auto, left, centre, right or justify; colour takes auto (follow headings.colour), " +
        "text, heading (the theme's heading colour), accent, secondary, muted or #RRGGBB. A paragraph's own " +
        "alignment still wins. No space is added above the first line of a document or a page. A terminal has no " +
        "sizes and rounds space to whole rows, so auto there climbs a ladder: level 1 bold and underlined, 2 bold, " +
        "3 bold italic, and levels 4 to 6 bold in the accent, string and muted colours; set a key to take a level " +
        "off it. A rule in a terminal is a line of box-drawing cells in the row below the heading, which " +
        "space_after auto reserves"
    )
  ) ++ (1 to 6).toList.flatMap(headingLevel) ++ List(
    field(
      "headings.colour",
      "Colour of every heading: auto (rich-text headings in the text colour, Markdown headings in the heading " +
        "colour), text, heading, accent, secondary or muted, for both kinds of document"
    ),
    field("headings.damping", "Grow heading sizes more slowly above a body of damping_threshold points"),
    field("headings.damping_threshold", "Body size, in points before any device scale, above which damping starts"),
    blank,
    section(
      "Chapter openings: the first paragraph after each chapter title (and, per scene_break, after a scene break) " +
        "can be set off. A document can override every one of these"
    ),
    field("openings.enabled", "Set off chapter openings"),
    field(
      "openings.letter",
      "The opening letter: drop, raised or hybrid (a raised letter that sinks hybrid_sink_lines lines)"
    ),
    field("openings.hybrid_sink_lines", "Lines a hybrid opening letter sinks (2-6)"),
    field("openings.small_caps", "Set an opening's first line in small capitals"),
    field(
      "openings.epigraph",
      "Which paragraphs count as an epigraph before the opening: auto, never or marker (only paragraphs carrying " +
        "epigraph_marker)"
    ),
    field("openings.epigraph_marker", "The marker that makes a paragraph an epigraph when epigraph is marker"),
    field("openings.scene_break", "How the paragraph after a scene break is set off: none, small-caps or full"),
    field(
      "openings.hand_drop_cap",
      "For an opening that already has a hand-made drop cap: hand, hand-small-caps or opening"
    ),
    blank,
    section("Look"),
    field("ui.density", "Interface density: compact, comfortable or spacious"),
    field(
      "ui.diagnostic_highlight_blend_weight",
      "How strongly a misspelled-word or diagnostic highlight's severity colour shows through (0.0-1.0)"
    ),
    field(
      "ui.file_dialog",
      "File dialogs for open and save: auto uses the system dialog unless GTK's schemas are missing (which would " +
        "crash the app), then Swing's own; native always uses the system dialog; swing never does. Needs a restart"
    ),
    field("ui.element_gap", "Space between interface elements (0-8), or auto to follow the density"),
    field("ui.outline_thickness", "Thickness of outlines and borders, in pixels (1-8)"),
    field(
      "ui.corner_radius",
      "Corner radius in pixels (0 to 32; 0 is square; a value outside the range is clamped and reported)"
    ),
    field(
      "ui.docked_corner_style",
      "Style of docked panels, the status bar and the tab strip: floating insets them by the element gap so every " +
        "corner rounds; flush keeps them against the window and rounds only the corners facing the workspace"
    ),
    field("ui.pane_header_corners", "Whether the editor pane header's top corners are rounded or square"),
    field("ui.pane_header_style", "quiet marks the active pane's header with bold and a line; filled colours it in"),
    field("ui.list_rows", "Palette and settings rows: two-line, one-line, or auto (one-line at Compact)"),
    field("ui.readout.enabled", "Show a quiet line after the cursor's line saying where the resting caret is"),
    field("ui.readout.rest_ms", "Milliseconds the caret rests before the readout shows"),
    field(
      "ui.layout",
      "minimal starts with line numbers, pane headers, the status bar, the tab strip and the scrollbar all off, " +
        "docked chrome flush against the window and a margin at each side of the text; conventional with all of them " +
        "on, docked chrome floating and no margin. It only chooses what those start as: any of their own keys " +
        "(editor.line_numbers, editor.pane_headers, status.placement, editor.tab_strip, editor.scrollbar, " +
        "ui.docked_corner_style, editor.text_area.left, editor.text_area.right) set anywhere in this file wins"
    ),
    field(
      "ui.menu_bar",
      "Menu bar in the desktop window: hidden (every command stays in the command runner), alt (shown while Alt is " +
        "tapped on its own) or visible (always shown). Applies after restart"
    ),
    field("ui.menu_bar_letters", "Underline menu letters: on-alt (Alt held, bar shown by Alt, menu open) or always"),
    section(
      "Summon: hold a chord to show hidden chrome for as long as it is held: the modifiers with the letter of the " +
        "element. Press the lock key while holding it to keep the element shown; press the chord again to hide it. " +
        "The terminal cannot see a key released, so there the chord shows and locks, and pressing it again hides"
    ),
    field("ui.summon.modifiers", "The modifiers every summon chord holds"),
    field("ui.summon.lock", "The key that keeps a summoned element shown"),
    field("ui.summon.line_numbers", "The letter that summons line numbers, or off for no chord"),
    field("ui.summon.status_bar", "The letter that summons the status bar, or off for no chord"),
    field("ui.summon.tab_strip", "The letter that summons the tab strip, or off for no chord"),
    field("ui.summon.scrollbar", "The letter that summons the scrollbar, or off for no chord"),
    field("ui.summon.pane_headers", "The letter that summons pane headers, or off for no chord"),
    section(
      "Where Escape in a focused panel returns focus, per app mode: editor (the active pane) or previous (whatever " +
        "had focus before the panel)"
    ),
    field("ui.panel.escape_returns_to.code", "Where Escape returns focus in code mode"),
    field("ui.panel.escape_returns_to.prose", "Where Escape returns focus in prose mode"),
    section("Command runner; auto follows the interface density and the window height"),
    field("ui.command_runner.visible_rows", "Rows of results the command runner shows"),
    field("ui.command_runner.item_gap_rows", "Blank rows between two results"),
    field("ui.command_runner.cursor_gap_rows", "Rows between the cursor and a command runner opened near it"),
    field("ui.command_runner.show_key_hints", "Show each command's key binding beside it"),
    field("ui.settings.group_previews", "Preview a selected settings group's contents beneath it, dimmed"),
    field(
      "ui.command_runner.cursor_peek.enabled",
      "Hold or double-tap a bare modifier to peek the command runner near the cursor"
    ),
    field("ui.command_runner.cursor_peek.modifier", "The modifier that peeks: ctrl, alt, shift or meta"),
    field("ui.command_runner.cursor_peek.tap_window_ms", "Milliseconds two taps may be apart to count as a double tap"),
    field("ui.command_runner.cursor_peek.placement", "Where the peek opens: abovecursor or belowcursor"),
    field("ui.render.fps", "Frame-rate cap: 30, 60, 90, 120 or uncapped"),
    field(
      "ui.render.damage_granularity",
      "Damage granularity the renderer honours: rows redraws whole visible lines; cells honours column ranges on " +
        "monospaced buffers only, falling back to rows for proportional or ligature-shaped text"
    ),
    field(
      "ui.render.backend",
      "Renderer for the window: auto uses Skia's GPU layer where it loads, falling back to Skia on the CPU if the " +
        "layer cannot be made; skia or skia-raster (Skia on the CPU, any display) forces one. " +
        "SERENITY_RENDER_BACKEND overrides this. Needs a restart"
    ),
    field(
      "ui.render.wayland",
      "On a Wayland session on native Wayland: skia-raster, the default, paints Skia on the CPU; xwayland switches to " +
        "the X11 toolkit so Skia's GPU layer can run. SERENITY_WAYLAND_RENDER overrides this. Needs a restart"
    ),
    field(
      "ui.render.skia_vsync",
      "Make Skia's GPU layer wait for the display's vertical blank before it presents a frame. Off by default: it " +
        "adds a few milliseconds of latency, and compositors (Hyprland, GNOME, Windows, macOS) do not tear without " +
        "it. Turn it on if you see tearing, for example on X11 without a compositor. SKIKO_VSYNC_ENABLED or " +
        "-Dskiko.vsync.enabled beat this. Needs a restart"
    ),
    field(
      "ui.render.skia_frames",
      "What Skia's GPU layer is handed for each frame. image paints the frame on a CPU surface that keeps its pixels, " +
        "so a typing frame repaints only what changed, and the layer draws the result; picture records the frame and " +
        "has the layer replay it. image was about four times faster to the screen on the reference laptop. " +
        "-Dserenity.skia.layerFrames beats this. Needs a restart"
    ),
    field(
      "ui.render.cache_capacity",
      "Entries each of the renderer's bounded frame-state caches holds. 64 suits a single window; raise it for a " +
        "session with many surfaces open at once"
    ),
    field(
      "ui.render.frame_timing",
      "Log a [FRAME] timing summary (input, render and paint latency) to the app log every 5 seconds"
    ),
    field(
      "ui.render.latency_trace",
      "Log a [LATENCY] line per keystroke (each stage from key event to paint) and a summary every 5 seconds"
    ),
    field(
      "startup.warm_up",
      "After the first frame, briefly exercise typing and drawing off-screen so early keystrokes are not slow"
    ),
    field(
      "performance.memory.compact",
      "Return unused heap to the operating system sooner (smaller idle memory, a little more collector work). Under " +
        "G1 it sets MinHeapFreeRatio=10, MaxHeapFreeRatio=30 and G1PeriodicGCInterval=30000; false leaves the JVM's " +
        "launch values alone. Needs a restart"
    ),
    blank,
    field(
      "window.chrome",
      "Window chrome: auto uses themed chrome on Linux; native preserves OS snap and window animations; native-themed " +
        "uses Windows system chrome colours; custom is themed and applies after restart"
    ),
    field("window.preferred.width", "Preferred desktop window width, in pixels; empty uses the default"),
    field("window.preferred.height", "Preferred desktop window height, in pixels; empty uses the default"),
    blank,
    section(
      "Theme: when following the operating system, the theme is checked again at startup and on window focus; " +
        "picking a theme by hand turns following off"
    ),
    field("theme.follow_system", "Follow the operating system's light, dark or high-contrast setting"),
    field("theme.light", "Theme used while the operating system is in light mode"),
    field("theme.dark", "Theme used while the operating system is in dark mode"),
    field("theme.high_contrast", "Theme used while the operating system is in high-contrast mode"),
    blank,
    group(
      "lsp.<language>.enabled, .command, .args",
      "Language server overrides, per language: whether its server runs, the command that starts it and the " +
        "arguments it is given"
    )(config => ConfigGroups.lsp(config.languageToolsConfig.lspUserConfig)),
    blank,
    section("Spell check, for prose buffers"),
    field("spellcheck.enabled", "Check spelling in prose buffers"),
    field("spellcheck.languages", "Languages to check against, as a list of codes such as [\"en-GB\"]"),
    field("spellcheck.dictionary_paths", "Extra folders to load dictionaries from"),
    field("spellcheck.words", "Words always accepted as correctly spelled"),
    blank,
    platformGroup(
      "hotkey.<action>",
      "Hotkey overrides: only the bindings you changed are listed, as hotkey.<action> = [\"ctrl+alt+k\"]; anything " +
        "not listed keeps its default, and [] unbinds an action"
    )((config, osName) => ConfigGroups.hotkeys(config, osName)),
    blank,
    platformGroup(
      "hotkey.command.<id>",
      "Keys for any palette command, by its id: hotkey.command.<id> = [\"ctrl+alt+k\"]; [] unbinds it"
    )((config, osName) => ConfigGroups.commandHotkeys(config, osName)),
    blank,
    Entry.Group(
      "keymap.*",
      "Keys for moving and selecting in the editor, running the command runner's choice and closing dialogs",
      (config, _) => ConfigGroups.keymaps(config),
      keymapDocs.get
    )
  )
