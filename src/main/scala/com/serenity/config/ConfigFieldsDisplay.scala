package com.serenity.config

import AppConfigOps.*

/** Rendering cadence and everything `display.*`: chrome rows, wrap, scrolling, toolbar. */
private[config] object ConfigFieldsDisplay:

  import ConfigFieldSyntax.*
  import FieldCodec.*

  val fields: List[ConfigField[?]] = List(
    // -- Rendering and display -------------------------------------------------------------------------------------------
    named("ui.render.fps", "renderFpsTarget", "render.fps", "render_fps", "ui_render_fps")(
      enumerated(
        RenderFpsTarget.values,
        RenderFpsTarget.fromConfigKey,
        _.configKey,
        text => RenderFpsTarget.values.find(_.toString == text)
      )
    )(_.surfaceConfig.renderFpsTarget, (config, value) => config.withRenderFpsTarget(value)),
    named(
      "ui.render.damage_granularity",
      "renderDamageGranularity",
      "render.damage_granularity",
      "render.damage.granularity",
      "render_damage_granularity"
    )(
      enumerated(
        RenderDamageGranularity.values,
        RenderDamageGranularity.fromConfigKey,
        _.configKey,
        text => RenderDamageGranularity.values.find(_.toString == text)
      )
    )(
      _.surfaceConfig.renderDamageGranularity,
      (config, value) => config.withRenderDamageGranularity(value)
    ),
    named("ui.render.backend", "renderBackend", "render.backend", "render_backend")(
      enumerated(
        RenderBackendSetting.values,
        RenderBackendSetting.fromConfigKey,
        _.configKey,
        text => RenderBackendSetting.values.find(_.toString == text)
      )
    )(_.surfaceConfig.renderBackend, (config, value) => config.withRenderBackend(value)),
    named("ui.render.wayland", "renderWayland", "render.wayland", "render_wayland")(
      enumerated(
        WaylandRender.values,
        WaylandRender.fromConfigKey,
        _.configKey,
        text => WaylandRender.values.find(_.toString == text)
      )
    )(_.surfaceConfig.renderWayland, (config, value) => config.withRenderWayland(value)),
    field(
      "ui.render.cache_capacity",
      "render.frame_state_cache_capacity",
      "render.frame_state.cache_capacity",
      "render_frame_state_cache_capacity"
    )(
      int.between(AppConfig.MinRendererFrameStateCacheCapacity, AppConfig.MaxRendererFrameStateCacheCapacity)
    )(
      _.surfaceConfig.rendererFrameStateCacheCapacity,
      (config, value) => config.withRendererFrameStateCacheCapacity(value)
    ),
    field("ui.render.skia_vsync", "render.skia_vsync", "render_skia_vsync")(boolean)(
      _.surfaceConfig.renderSkiaVsync,
      (config, value) => config.withRenderSkiaVsync(value)
    ),
    named("ui.render.skia_frames", "renderSkiaFrames", "render.skia_frames", "render_skia_frames")(
      enumerated(
        SkiaFrames.values,
        SkiaFrames.fromConfigKey,
        _.configKey,
        text => SkiaFrames.values.find(_.toString == text)
      )
    )(_.surfaceConfig.renderSkiaFrames, (config, value) => config.withRenderSkiaFrames(value)),
    field("ui.render.frame_timing", "render.frame_timing", "render_frame_timing")(boolean)(
      _.surfaceConfig.frameTimingEnabled,
      (config, value) => config.withFrameTiming(value)
    ),
    field("ui.render.latency_trace", "render.latency_trace", "render_latency_trace")(boolean)(
      _.surfaceConfig.latencyTraceEnabled,
      (config, value) => config.withLatencyTrace(value)
    ),
    field("startup.warm_up", "startup_warm_up")(boolean)(
      _.surfaceConfig.startupWarmUpEnabled,
      (config, value) => config.withStartupWarmUp(value)
    ),
    field("performance.memory.compact")(boolean)(
      _.surfaceConfig.memoryCompactionEnabled,
      (config, value) => config.withMemoryCompaction(value)
    ),
    named("editor.word_wrap", "wordWrapEnabled", "display.word_wrap", "display.word.wrap", "display_word_wrap")(
      boolean
    )(
      _.surfaceConfig.wordWrapEnabled,
      (config, value) => config.withWordWrap(value)
    ),
    field("editor.scrollbar")(boolean)(
      _.surfaceConfig.scrollbarEnabled,
      (config, value) => config.withScrollbar(value)
    ),
    field("editor.tab_strip")(
      enumerated(
        TabStripMode.values,
        TabStripMode.fromConfigKey,
        _.configKey,
        text => TabStripMode.values.find(_.toString == text)
      )
    )(
      _.surfaceConfig.tabStrip,
      (config, value) => config.withTabStrip(value)
    ),
    // Not `filtered`: an out-of-range width is clamped, and `ConfigManager.invalidEntry` reports it.
    field("editor.tab_max_width")(
      int.mapped(TabMaxWidth.clamp, width => width).bounded(TabMaxWidth.Min, TabMaxWidth.Max)
    )(
      _.surfaceConfig.tabMaxWidth,
      (config, value) => config.withTabMaxWidth(value)
    ),
    named(
      "editor.visual_line_navigation",
      "visualLineCursorNavigation",
      "display.visual_line_navigation",
      "display.visual.line.navigation",
      "display_visual_line_navigation"
    )(boolean)(
      _.surfaceConfig.visualLineCursorNavigation,
      (config, value) => config.withVisualLineCursorNavigation(value)
    ),
    field("editor.find.live_search")(boolean)(
      _.editorConfig.find.liveSearch,
      (config, value) => config.withFindLiveSearch(value)
    ),
    field("editor.find.settle_delay_ms")(long.atLeast(0L))(
      _.editorConfig.find.settleDelayMillis,
      (config, value) => config.withFindSettleDelayMillis(value)
    ),
    named(
      "editor.typewriter_scrolling",
      "typewriterScrollingEnabled",
      "display.typewriter_scrolling",
      "display.typewriter.scrolling",
      "display_typewriter_scrolling"
    )(boolean)(
      _.surfaceConfig.typewriterScrollingEnabled,
      (config, value) => config.withTypewriterScrolling(value)
    ),
    named("editor.cursor.offscreen_surfaces", "offscreenCursorSurfaces")(
      enumerated(
        OffscreenCursorSurfaces.values,
        OffscreenCursorSurfaces.fromConfigKey,
        _.configKey,
        text => OffscreenCursorSurfaces.values.find(_.toString == text)
      )
    )(_.surfaceConfig.offscreenCursorSurfaces, (config, value) => config.withOffscreenCursorSurfaces(value)),
    field("notices.placement")(
      enumerated(
        NoticePlacement.values,
        NoticePlacement.fromConfigKey,
        _.configKey,
        text => NoticePlacement.values.find(_.toString == text)
      )
    )(_.surfaceConfig.noticePlacement, (config, value) => config.withNoticePlacement(value)),
    field("notices.tint")(
      enumerated(
        NoticeTint.values,
        NoticeTint.fromConfigKey,
        _.configKey,
        text => NoticeTint.values.find(_.toString == text)
      )
    )(_.surfaceConfig.noticeTint, (config, value) => config.withNoticeTint(value)),
    field("notices.accent_bar")(boolean)(
      _.surfaceConfig.noticeAccentBar,
      (config, value) => config.withNoticeAccentBar(value)
    ),
    field("ui.find.width")(enumerated(FindWidth.values, FindWidth.fromConfigKey, _.configKey))(
      _.surfaceConfig.findWidth,
      (config, value) => config.withFindWidth(value)
    ),
    field("ui.context_menu.contents")(
      enumerated(ContextMenuContents.values, ContextMenuContents.fromConfigKey, _.configKey)
    )(
      _.surfaceConfig.contextMenuContents,
      (config, value) => config.withContextMenuContents(value)
    ),
    field("ui.context_menu.dividers")(boolean)(
      _.surfaceConfig.contextMenuDividers,
      (config, value) => config.withContextMenuDividers(value)
    ),
    // Column-based document layout (issue #1338, Phase 1): global toggle, only takes effect while word wrap is also
    // on. `columnGap` is clamped by `SurfaceConfig.normalized`, not filtered here.
    named(
      "editor.column_mode",
      "columnModeEnabled",
      "display.column_mode",
      "display.column.mode",
      "display_column_mode"
    )(boolean)(
      _.surfaceConfig.columnModeEnabled,
      (config, value) => config.withColumnMode(value)
    ),
    field("editor.wrap_column")(wrapColumn)(
      _.surfaceConfig.wrapColumn,
      (config, value) => config.withWrapColumn(value)
    ),
    named(
      "editor.column_gap",
      "columnGap",
      "display.column_gap",
      "display.column.gap",
      "display_column_gap"
    )(int.flooredAt(0))(
      _.surfaceConfig.columnGap,
      (config, value) => config.withColumnGap(value)
    ),
    // Multi-column e-reader layout (issue #1338, Phase 2 / slice 4): count-driven mode. `auto` (the default) keeps
    // today's width-driven column count; a positive integer pins exactly that many columns.
    named(
      "editor.column_count",
      "columnCount",
      "display.column_count",
      "display.column.count",
      "display_column_count"
    )(
      int.atLeast(1).orAuto
    )(
      _.surfaceConfig.columnCount,
      (config, value) => config.withColumnCount(value)
    ),
    named(
      "editor.line_numbers",
      "showLineNumbers",
      "display.line_numbers",
      "display.line.numbers",
      "display_line_numbers"
    )(boolean)(
      _.surfaceConfig.showLineNumbers,
      (config, value) => config.withLineNumbers(value)
    ),
    named("editor.line_number_side", "lineNumberSide", "display.line_number_side", "display.line.number.side")(
      enumerated(
        LineNumberSide.values,
        LineNumberSide.fromConfigKey,
        _.configKey,
        text => LineNumberSide.values.find(_.toString == text)
      )
    )(
      _.surfaceConfig.lineNumberLayout.side,
      (config, value) => config.withLineNumberLayout(config.lineNumberLayout.copy(side = value))
    ),
    field("editor.line_number_divider")(
      enumerated(LineNumberDivider.values, LineNumberDivider.fromConfigKey, _.configKey)
    )(
      _.surfaceConfig.lineNumberDivider,
      (config, value) => config.withLineNumberDivider(value)
    ),
    named(
      "editor.line_number_margin_left",
      "lineNumberMarginLeft",
      "display.line_number_margin_left",
      "display.line.number.margin.left"
    )(
      int.between(0, LineNumberLayout.MaxCells).orAuto
    )(
      _.surfaceConfig.lineNumberLayout.marginLeft,
      (config, value) => config.withLineNumberLayout(config.lineNumberLayout.copy(marginLeft = value))
    ),
    named(
      "editor.line_number_margin_right",
      "lineNumberMarginRight",
      "display.line_number_margin_right",
      "display.line.number.margin.right"
    )(
      int.between(0, LineNumberLayout.MaxCells)
    )(
      _.surfaceConfig.lineNumberLayout.marginRight,
      (config, value) => config.withLineNumberLayout(config.lineNumberLayout.copy(marginRight = value))
    ),
    named(
      "editor.line_number_padding",
      "lineNumberPadding",
      "display.line_number_padding",
      "display.line.number.padding"
    )(
      int.between(0, LineNumberLayout.MaxCells).orAuto
    )(
      _.surfaceConfig.lineNumberLayout.padding,
      (config, value) => config.withLineNumberLayout(config.lineNumberLayout.copy(padding = value))
    ),
    field("editor.comments", "display.comments", "display_comments")(
      enumerated(
        CommentDisplayMode.values,
        CommentDisplayMode.fromConfigKey,
        _.configKey,
        text => CommentDisplayMode.values.find(_.toString == text)
      )
    )(
      _.surfaceConfig.commentDisplayMode,
      (config, value) => config.withCommentDisplayMode(value)
    ),
    named(
      "editor.pane_headers",
      "showPaneHeaders",
      "display.pane_headers",
      "display.pane.headers",
      "display_pane_headers"
    )(boolean)(
      _.surfaceConfig.showPaneHeaders,
      (config, value) => config.withPaneHeaders(value)
    ),
    named(
      "editor.focused_text_body",
      "focusedTextBodyEnabled",
      "display.focused_text_body",
      "display.focused.text.body",
      "display_focused_text_body"
    )(boolean)(_.surfaceConfig.focusedTextBodyEnabled, (config, value) => config.withFocusedTextBody(value)),
    named(
      "editor.contextual_toolbar",
      "contextualToolbarEnabled",
      "display.contextual_toolbar",
      "display.contextual.toolbar",
      "display_contextual_toolbar"
    )(boolean)(_.surfaceConfig.contextualToolbarEnabled, (config, value) => config.withContextualToolbarEnabled(value)),
    named(
      "editor.contextual_toolbar_mode",
      "contextualToolbarDisplayMode",
      "display.contextual_toolbar_mode",
      "display.contextual.toolbar.mode",
      "display_contextual_toolbar_mode"
    )(
      enumerated(
        ToolbarDisplayMode.values,
        ToolbarDisplayMode.fromConfigKey,
        _.configKey,
        text => ToolbarDisplayMode.values.find(_.toString == text)
      )
    )(
      _.surfaceConfig.contextualToolbarDisplayMode,
      (config, value) => config.withContextualToolbarDisplayMode(value)
    )
  )
