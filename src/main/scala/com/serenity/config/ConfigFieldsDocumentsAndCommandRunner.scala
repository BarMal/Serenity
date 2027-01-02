package com.serenity.config

import com.serenity.keystroke.Modifier
import com.serenity.state.models.SurfacePlacement
import com.serenity.ui.theme.{DropCapColour, DropCapGap}

import AppConfigOps.*

/** Document defaults, editor basics and the command runner's own knobs. */
private[config] object ConfigFieldsDocumentsAndCommandRunner:

  import ConfigFieldSyntax.*
  import FieldCodec.*

  private val dropCapGap: FieldCodec[Float] =
    float.between(DropCapGap.Range._1, DropCapGap.Range._2)

  val fields: List[ConfigField[?]] = List(
    // -- Documents and editor --------------------------------------------------------------------------------------------
    named(
      "editor.markdown_view",
      "markdownViewMode",
      "document.markdown_view",
      "document.markdown.view",
      "document_markdown_view"
    )(
      enumerated(
        MarkdownViewMode.values,
        MarkdownViewMode.fromConfigKey,
        _.configKey,
        text => MarkdownViewMode.values.find(_.toString == text)
      )
    )(_.markdownViewMode, (config, value) => config.withMarkdownViewMode(value)),
    field("document.markdown_live_in_terminal")(boolean)(
      _.documentConfig.markdownLiveInTerminal,
      (config, value) => config.withMarkdownLiveInTerminal(value)
    ),
    named(
      "editor.default_document_mode",
      "defaultDocumentMode",
      "document.default_mode",
      "document.default.mode",
      "document_default_mode"
    )(
      enumerated(
        DefaultDocumentMode.values,
        DefaultDocumentMode.fromConfigKey,
        _.configKey,
        text => DefaultDocumentMode.values.find(_.toString == text)
      )
    )(_.defaultDocumentMode, (config, value) => config.withDefaultDocumentMode(value)),
    field("document.word_goal", "word_goal")(int.atLeast(1).orAuto)(
      _.documentConfig.wordGoal,
      (config, value) => config.withWordGoal(value)
    ),
    field("document.words_today")(enumeratedValues(WordsTodayCount.values, _.configKey))(
      _.documentConfig.wordsToday,
      (config, value) => config.withWordsToday(value)
    ),
    field("document.day_start")(enumeratedValues(DayStartMode.values, _.configKey))(
      _.documentConfig.dayStart,
      (config, value) => config.withDayStart(value)
    ),
    field("document.day_start_idle_hours")(int.atLeast(1))(
      _.documentConfig.dayStartIdleHours,
      (config, value) => config.withDayStartIdleHours(value)
    ),
    field("document.comment_author")(string.filtered(_.nonEmpty).orAuto)(
      _.documentConfig.commentAuthor,
      (config, value) => config.withCommentAuthor(value)
    ),
    field("document.drop_caps_enabled", "drop_caps_enabled")(boolean)(
      _.documentConfig.dropCapsEnabled,
      (config, value) => config.withDropCapsEnabled(value)
    ),
    field("document.drop_cap_gap")(dropCapGap)(
      _.documentConfig.dropCapGapEm,
      (config, value) => config.withDropCapGapEm(value)
    ),
    field("document.drop_cap_colour")(
      spelled(SettingKind.Colour(DropCapColour.names), DropCapColour.fromConfigKey, DropCapColour.configKey)
    )(
      _.documentConfig.dropCapColour,
      (config, value) => config.withDropCapColour(value)
    ),
    field("document.chapter_ghosts")(boolean)(
      _.documentConfig.chapterGhosts,
      (config, value) => config.withChapterGhosts(value)
    ),
    field("document.analysis_debounce_ms")(long.atLeast(0L))(
      _.documentConfig.analysisDebounceMillis,
      (config, value) => config.withAnalysisDebounceMillis(value)
    ),
    field("document.outline_debounce_ms")(long.atLeast(0L))(
      _.documentConfig.outlineDebounceMillis,
      (config, value) => config.withOutlineDebounceMillis(value)
    ),
    field("startup.on_launch")(
      enumerated(
        LaunchBehaviour.values,
        LaunchBehaviour.fromConfigKey,
        _.configKey,
        text => LaunchBehaviour.values.find(_.toString == text)
      )
    )(_.launchBehaviour, (config, value) => config.withLaunchBehaviour(value)),
    field("files.auto_save")(
      enumerated(
        AutoSaveMode.values,
        AutoSaveMode.fromConfigKey,
        _.configKey,
        text => AutoSaveMode.values.find(_.toString == text)
      )
    )(_.autoSaveConfig.mode, (config, value) => config.withAutoSaveMode(value)),
    field("files.auto_save_delay_ms")(long.atLeast(AutoSaveConfig.MinDelayMillis))(
      _.autoSaveConfig.delayMillis,
      (config, value) => config.withAutoSaveDelayMillis(value)
    ),
    named("workspace.mode", "appMode", "app.mode")(
      enumerated(AppMode.values, AppMode.fromConfigKey, _.configKey, text => AppMode.values.find(_.toString == text))
    )(_.appMode, (config, value) => config.withAppMode(value)),
    field("workspace.show_all_settings", "app.show_all_settings", "app_show_all_settings")(boolean)(
      _.showAllSettingsRegardlessOfMode,
      (config, value) => config.withShowAllSettingsRegardlessOfMode(value)
    ),
    named(
      "workspace.minimum_pane_width",
      "minimumPaneWidth",
      "editor.minimum_pane_width",
      "editor.minimum.pane.width",
      "editor_minimum_pane_width"
    )(
      int.flooredAt(1)
    )(_.editorConfig.minimumPaneWidth, (config, value) => config.withMinimumPaneWidth(value)),
    named("editor.wheel_scroll_lines", "wheelScrollLines", "input.wheel_scroll_lines", "input_wheel_scroll_lines")(
      int.bounded(WheelScrollLines.Min, WheelScrollLines.Max)
    )(
      _.inputConfig.wheelScrollLines,
      (config, value) => config.withWheelScrollLines(value)
    ),
    field("editor.clipboard.primary_selection")(boolean)(
      _.inputConfig.primarySelection,
      (config, value) => config.withPrimarySelection(value)
    ),
    field("explorer.open_mode")(
      enumerated(
        ExplorerOpenMode.values,
        ExplorerOpenMode.fromConfigKey,
        _.configKey,
        text => ExplorerOpenMode.values.find(_.toString == text)
      )
    )(_.inputConfig.explorerOpenMode, (config, value) => config.withExplorerOpenMode(value)),

    // -- Command runner --------------------------------------------------------------------------------------------------
    field(
      "ui.command_runner.visible_rows",
      "command_runner.visible_rows",
      "command.runner.visible.rows",
      "command_runner_visible_rows"
    )(
      int
        .between(AppConfig.MinCommandRunnerVisibleRows, AppConfig.MaxCommandRunnerVisibleRows)
        .orAuto
    )(_.surfaceConfig.commandRunnerVisibleRows, (config, value) => config.withCommandRunnerVisibleRows(value)),
    field(
      "ui.command_runner.item_gap_rows",
      "command_runner.item_gap_rows",
      "command.runner.item.gap.rows",
      "command_runner_item_gap_rows"
    )(
      double
        .between(AppConfig.MinCommandRunnerItemGapRows, AppConfig.MaxCommandRunnerItemGapRows)
        .orAuto
    )(_.surfaceConfig.commandRunnerItemGapRows, (config, value) => config.withCommandRunnerItemGapRows(value)),
    field(
      "ui.command_runner.cursor_gap_rows",
      "command_runner.cursor_gap_rows",
      "command.runner.cursor.gap.rows",
      "command_runner_cursor_gap_rows"
    )(
      double
        .between(AppConfig.MinCommandRunnerCursorGapRows, AppConfig.MaxCommandRunnerCursorGapRows)
        .orAuto
    )(_.surfaceConfig.commandRunnerCursorGapRows, (config, value) => config.withCommandRunnerCursorGapRows(value)),
    field(
      "ui.command_runner.show_key_hints",
      "command_runner.show_key_hints",
      "command.runner.show.key.hints",
      "command_runner_show_key_hints"
    )(boolean)(
      _.surfaceConfig.commandRunnerShowKeyHints,
      (config, value) => config.withCommandRunnerShowKeyHints(value)
    ),
    field(
      "ui.settings.group_previews",
      "settings.group_previews",
      "settings.group.previews",
      "settings_group_previews"
    )(boolean)(_.surfaceConfig.settingsGroupPreviews, (config, value) => config.withSettingsGroupPreviews(value)),
    field(
      "ui.palette.result_count",
      "palette.result_count",
      "palette.result.count",
      "palette_result_count"
    )(boolean)(_.surfaceConfig.paletteResultCount, (config, value) => config.withPaletteResultCount(value)),
    field(
      "ui.palette.underline_matches",
      "palette.underline_matches",
      "palette.underline.matches",
      "palette_underline_matches"
    )(boolean)(_.surfaceConfig.paletteUnderlineMatches, (config, value) => config.withPaletteUnderlineMatches(value)),
    field(
      "ui.palette.section_headings",
      "palette.section_headings",
      "palette.section.headings",
      "palette_section_headings"
    )(boolean)(_.surfaceConfig.paletteSectionHeadings, (config, value) => config.withPaletteSectionHeadings(value)),
    field(
      "ui.palette.inline_completion",
      "palette.inline_completion",
      "palette.inline.completion",
      "palette_inline_completion"
    )(boolean)(
      _.surfaceConfig.paletteInlineCompletion,
      (config, value) => config.withPaletteInlineCompletion(value)
    ),
    field("ui.transitions.level")(
      enumerated(
        MotionSetting.values,
        MotionSetting.fromConfigKey,
        _.configKey,
        text => MotionSetting.values.find(_.toString == text)
      )
    )(_.surfaceConfig.motion, (config, value) => config.withMotion(value)),
    field("ui.transitions.panels")(boolean)(
      _.surfaceConfig.panelAnimation,
      (config, value) => config.withPanelAnimation(value)
    ),
    field("ui.transitions.opening_zoom")(boolean)(
      _.surfaceConfig.openingZoom,
      (config, value) => config.withOpeningZoom(value)
    ),
    field(
      "ui.palette.recent_count",
      "palette.recent_count",
      "palette.recent.count",
      "palette_recent_count"
    )(int.between(SurfaceConfig.MinPaletteRecentCount, SurfaceConfig.MaxPaletteRecentCount))(
      _.surfaceConfig.paletteRecentCount,
      (config, value) => config.withPaletteRecentCount(value)
    ),
    field(
      "ui.command_runner.cursor_peek.enabled",
      "command_runner.cursor_peek.enabled",
      "command.runner.cursor.peek.enabled",
      "command_runner.cursor_peek",
      "command.runner.cursor.peek",
      "command_runner_cursor_peek"
    )(boolean)(
      _.surfaceConfig.commandRunnerCursorPeekEnabled,
      (config, value) => config.withCommandRunnerCursorPeekEnabled(value)
    ),
    field(
      "ui.command_runner.cursor_peek.modifier",
      "command_runner.cursor_peek.modifier",
      "command.runner.cursor.peek.modifier"
    )(lowercased(Modifier.values))(
      _.surfaceConfig.commandRunnerCursorPeekModifier,
      (config, value) => config.withCommandRunnerCursorPeekModifier(value)
    ),
    field(
      "ui.command_runner.cursor_peek.tap_window_ms",
      "command_runner.cursor_peek.tap_window_ms",
      "command.runner.cursor.peek.tap.window.ms"
    )(
      long.bounded(
        AppConfig.MinCommandRunnerCursorPeekTapWindowMillis,
        AppConfig.MaxCommandRunnerCursorPeekTapWindowMillis
      )
    )(
      _.surfaceConfig.commandRunnerCursorPeekTapWindowMillis,
      (config, value) => config.withCommandRunnerCursorPeekTapWindowMillis(value)
    ),
    // Above/below the cursor only (issue #1310: `SurfacePlacement.Corner` isn't a valid value here, and being a
    // parameterized case, it also means `.values` is no longer generated for the enum).
    field(
      "ui.command_runner.cursor_peek.placement",
      "command_runner.cursor_peek.placement",
      "command.runner.cursor.peek.placement"
    )(
      lowercased(Array(SurfacePlacement.AboveCursor, SurfacePlacement.BelowCursor))
    )(
      _.surfaceConfig.commandRunnerCursorPeekPlacement,
      (config, value) => config.withCommandRunnerCursorPeekPlacement(value)
    )
  )
