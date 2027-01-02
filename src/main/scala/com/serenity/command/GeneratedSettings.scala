package com.serenity.command

import com.serenity.ui.theme.HeadingStyle

/** A setting whose row is made from what the config registry says of it: its explanation, its value and what it takes.
  * Only what the registry cannot say is here.
  */
final private[command] case class GeneratedSetting(
    key: String,
    label: String,
    frontend: FrontendSupport = FrontendSupport.Both
)

/** A group that holds nothing but generated rows. */
final private[command] case class GeneratedGroup(
    parentId: String,
    id: String,
    label: String,
    hint: String,
    settings: List[GeneratedSetting]
)

/** Where each generated row goes. A setting that needs more than its registry entry has a row of its own instead; one
  * with neither fails `SettingsCoverageSpec`.
  */
private[command] object GeneratedSettings:

  import FrontendSupport.GuiOnly

  private def setting(key: String, label: String): GeneratedSetting = GeneratedSetting(key, label)

  private def headingLevel(level: Int): (String, List[GeneratedSetting]) =
    s"settings-heading-h$level" -> List(
      setting(s"headings.h$level.colour", "Colour"),
      setting(s"headings.h$level.underline", "Underline"),
      setting(s"headings.h$level.rule", "Rule Beneath")
    )

  /** Rows added at the end of a group that has rows of its own, by the group's id. */
  val appended: Map[String, List[GeneratedSetting]] = Map(
    "settings-workspace-layout" -> List(
      setting("explorer.open_mode", "Explorer Opens On"),
      setting("workspace.minimum_pane_width", "Minimum Pane Width")
    ),
    "settings-text-display" -> List(
      setting("editor.wrap_column", "Wrap Column"),
      setting("editor.column_mode", "E-reader Columns"),
      setting("editor.pane_headers", "Pane Headers"),
      setting("editor.tab_strip", "Tab Strip"),
      setting("editor.scrollbar", "Scrollbar"),
      setting("editor.comments", "Document Comments"),
      setting("editor.syntax_highlighting", "Syntax Highlighting"),
      setting("editor.unhighlighted_code", "Code Without Highlighting"),
      setting("editor.clipboard.primary_selection", "Middle-Click Paste"),
      setting("editor.line_number_divider", "Line Number Divider"),
      setting("editor.find.live_search", "Find as You Type"),
      setting("editor.find.settle_delay_ms", "Find Highlight Delay")
    ),
    "settings-document-defaults" -> List(
      setting("editor.smart_punctuation", "Smart Punctuation"),
      setting("document.drop_cap_gap", "Drop Cap Gap"),
      setting("document.drop_cap_colour", "Drop Cap Colour"),
      setting("document.chapter_ghosts", "Chapter Ghosts"),
      setting("document.words_today", "Words Today Count"),
      setting("document.day_start", "Writing Day Starts"),
      setting("document.day_start_idle_hours", "Hours Away Before a New Day")
    ),
    "settings-navigation" -> List(setting("document.comment_author", "Comment Author")),
    "settings-status-line" -> List(
      setting("status.foreground_color", "Status Text Colour"),
      setting("status.background_color", "Status Background Colour"),
      setting("status.background_alpha", "Status Background Opacity")
    ),
    "settings-typography" -> List(
      GeneratedSetting("typography.fallback.families", "Fallback Fonts", GuiOnly)
    ),
    "settings-headings" -> List(setting("headings.colour", "Heading Colour")),
    "settings-interface-layout" -> List(
      setting("ui.start_page", "Start Page"),
      setting("ui.panel_title_style", "Panel Titles"),
      setting("ui.pane_header_style", "Pane Header Style"),
      setting("ui.list_rows", "List Rows"),
      setting("ui.file_name.pane_header", "File Name in Pane Header"),
      setting("ui.file_name.tab", "File Name on Tab"),
      setting("ui.file_name.window_title", "File Name in Window Title"),
      setting("ui.readout.enabled", "Caret Readout"),
      setting("ui.readout.rest_ms", "Caret Readout Delay"),
      GeneratedSetting("ui.menu_bar_letters", "Menu Letter Underlines", GuiOnly),
      GeneratedSetting("ui.context_menu.contents", "Context Menu Contents"),
      GeneratedSetting("ui.context_menu.dividers", "Context Menu Dividers", GuiOnly),
      GeneratedSetting("ui.file_dialog", "File Dialog", GuiOnly),
      GeneratedSetting("ui.transitions.level", "Motion", GuiOnly),
      GeneratedSetting("ui.transitions.panels", "Animate the Palette", GuiOnly)
    ),
    "settings-cursor" -> List(
      setting("editor.cursor.active_color", "Cursor Colour"),
      setting("editor.cursor.inactive_color", "Inactive Cursor Colour"),
      setting("editor.cursor.blink_timeout_ms", "Stop Blinking After"),
      setting("editor.cursor.offscreen_surfaces", "Popups With the Cursor Out of View"),
      setting("ui.command_runner.cursor_peek.enabled", "Cursor Peek"),
      setting("ui.command_runner.cursor_peek.modifier", "Cursor Peek Key"),
      setting("ui.command_runner.cursor_peek.tap_window_ms", "Cursor Peek Double-Tap Time"),
      setting("ui.command_runner.cursor_peek.placement", "Cursor Peek Placement")
    ),
    "settings-look-advanced" -> List(
      GeneratedSetting("ui.render.skia_vsync", "Vertical Sync", GuiOnly),
      GeneratedSetting("ui.render.skia_frames", "Frame Recording", GuiOnly),
      setting("ui.render.cache_capacity", "Frame State Cache"),
      setting("ui.render.frame_timing", "Log Frame Timing"),
      setting("ui.render.latency_trace", "Log Typing Latency"),
      setting("startup.warm_up", "Warm Up After Starting"),
      setting("performance.memory.compact", "Return Unused Memory"),
      setting("document.analysis_debounce_ms", "Analysis Delay"),
      setting("document.outline_debounce_ms", "Outline Delay")
    ),
    "settings-language-tools" -> List(
      setting("ui.diagnostic_highlight_blend_weight", "Problem Highlight Strength"),
      setting("editor.large_file.optimizations", "Large File Mode"),
      setting("editor.large_file.warn_above_chars", "Warn About Files Above"),
      setting("editor.large_file.tooling_off_above_chars", "Turn Tools Off Above")
    ),
    "settings-experimental" -> List(
      GeneratedSetting("ui.transitions.opening_zoom", "Zoom Panels as They Open", GuiOnly)
    )
  ) ++ (1 to HeadingStyle.LevelCount).map(headingLevel)

  val groups: List[GeneratedGroup] = List(
    GeneratedGroup(
      "settings-editor",
      "settings-chapter-openings",
      "Chapter Openings",
      "First letters, small capitals, epigraphs and scene breaks",
      List(
        setting("openings.enabled", "Chapter Openings"),
        setting("openings.letter", "Opening Letter"),
        setting("openings.hybrid_sink_lines", "Opening Letter Sink"),
        setting("openings.small_caps", "Small Capitals"),
        setting("openings.epigraph", "Epigraphs"),
        setting("openings.epigraph_marker", "Epigraph Marker"),
        setting("openings.scene_break", "After a Scene Break"),
        setting("openings.hand_drop_cap", "Beside a Drop Cap Set by Hand")
      )
    ),
    GeneratedGroup(
      "settings-editor",
      "settings-export",
      "Manuscript Export",
      "Paper, type size and spacing of exported manuscripts",
      List(
        setting("export.typography.paper", "Paper Size"),
        setting("export.typography.font_size", "Export Font Size"),
        setting("export.typography.line_spacing", "Export Line Spacing"),
        setting("export.typography.margin", "Page Margin"),
        setting("export.typography.first_line_indent", "First Line Indent")
      )
    ),
    GeneratedGroup(
      "settings-look",
      "settings-notices",
      "Notices",
      "Where notices appear and how strongly they are tinted",
      List(
        setting("notices.placement", "Notice Placement"),
        setting("notices.tint", "Notice Tint"),
        setting("notices.accent_bar", "Notice Accent Bar")
      )
    )
  )

  val all: List[GeneratedSetting] = appended.values.toList.flatten ++ groups.flatMap(_.settings)

  /** Values whose config spelling does not read well with its words capitalised. */
  val valueLabels: Map[String, String] = Map(
    "abovecursor" -> "Above Cursor",
    "belowcursor" -> "Below Cursor"
  )
