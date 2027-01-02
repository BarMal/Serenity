package com.serenity.config

/** Command-runner spacing, unhighlighted code, render cadence, wheel-scroll, writing-day and find operations on
  * [[AppConfig]].
  *
  * These are extension methods in their own object rather than members of [[AppConfig]], so a call site reaches them by
  * importing this object: `import com.serenity.config.AppConfigOps.*`.
  */
object AppConfigOps:

  extension (appConfig: AppConfig)

    /** Counts the words written today net of cuts, or only what was added (#3225). */
    def withWordsToday(count: WordsTodayCount): AppConfig =
      appConfig.withDocumentConfig(appConfig.documentConfig.copy(wordsToday = count))

    /** Starts a writing day at midnight, or after the configured idle gap. */
    def withDayStart(mode: DayStartMode): AppConfig =
      appConfig.withDocumentConfig(appConfig.documentConfig.copy(dayStart = mode))

    /** The hours away after which a new writing day starts, when the day starts after idling. */
    def withDayStartIdleHours(hours: Int): AppConfig =
      appConfig.withDocumentConfig(appConfig.documentConfig.copy(dayStartIdleHours = hours))

    def withFindLiveSearch(enabled: Boolean): AppConfig =
      appConfig.withEditorConfig(
        appConfig.editorConfig.copy(find = appConfig.editorConfig.find.copy(liveSearch = enabled))
      )

    def withFindSettleDelayMillis(millis: Long): AppConfig =
      appConfig.withEditorConfig(
        appConfig.editorConfig.copy(find = appConfig.editorConfig.find.copy(settleDelayMillis = millis.max(0L)))
      )

    def withUnhighlightedCode(style: UnhighlightedCode): AppConfig =
      appConfig.withLanguageToolsConfig(appConfig.languageToolsConfig.copy(unhighlightedCode = style))

    def withPaletteResultCount(enabled: Boolean): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(paletteResultCount = enabled))

    def withPaletteUnderlineMatches(enabled: Boolean): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(paletteUnderlineMatches = enabled))

    def withPaletteSectionHeadings(enabled: Boolean): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(paletteSectionHeadings = enabled))

    def withPaletteRecentCount(count: Int): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(paletteRecentCount = count))

    def withPaletteInlineCompletion(enabled: Boolean): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(paletteInlineCompletion = enabled))

    def withMotion(motion: MotionSetting): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(motion = motion))

    def withPanelAnimation(enabled: Boolean): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(panelAnimation = enabled))

    def withOpeningZoom(enabled: Boolean): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(openingZoom = enabled))

    def withCommandRunnerVisibleRows(rows: Option[Int]): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(commandRunnerVisibleRows = rows))

    /** issue #1046 (review follow-up): the one place `commandRunnerVisibleRows` resolves against the current interface
      * density -- mirrors [[effectiveCommandRunnerItemGapRows]] below. An explicit override (from an old
      * `command_runner.visible_rows` config value) wins; otherwise it falls back to that density's own
      * [[InterfaceDensityMetrics.visibleRows]], the same "one density control" every other command palette
      * row-spacing/height knob already falls back to.
      */
    def effectiveCommandRunnerVisibleRows: Int =
      appConfig.surfaceConfig.commandRunnerVisibleRows.getOrElse(
        InterfaceDensityMetrics.forDensity(appConfig.interfaceDensity).visibleRows
      )

    def withCommandRunnerItemGapRows(rows: Option[Double]): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(commandRunnerItemGapRows = rows))

    /** issue #1046: the one place `commandRunnerItemGapRows` resolves against the current interface density -- an
      * explicit override (from an old `command_runner.item_gap_rows` config value) wins; otherwise it falls back to
      * that density's own [[InterfaceDensityMetrics.itemGapRows]], the same "one density control" every other command
      * palette row-spacing/height knob already falls back to.
      */
    def effectiveCommandRunnerItemGapRows: Double =
      appConfig.surfaceConfig.commandRunnerItemGapRows.getOrElse(
        InterfaceDensityMetrics.forDensity(appConfig.interfaceDensity).itemGapRows
      )

    def withCommandRunnerCursorGapRows(rows: Option[Double]): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(commandRunnerCursorGapRows = rows))

    /** issue #1046 (review follow-up): the one place `commandRunnerCursorGapRows` resolves -- mirrors
      * [[effectiveCommandRunnerItemGapRows]]/[[effectiveCommandRunnerVisibleRows]] above. An explicit override wins;
      * otherwise this falls back to the same chain [[com.serenity.ui.layout.FloatingSurfaceLayout]] already used pre-PR
      * for the command palette's cursor gap -- a general `uiElementGap` override (`ui.element_gap`) takes priority over
      * the density-derived [[InterfaceDensityMetrics.overlayGapRows]] default -- so this is not a behavior change, only
      * a named accessor for logic that used to live only in that layout code.
      */
    def effectiveCommandRunnerCursorGapRows: Double =
      appConfig.surfaceConfig.commandRunnerCursorGapRows.getOrElse(
        appConfig.uiElementGap
          .filter(_ > 0.0)
          .getOrElse(InterfaceDensityMetrics.forDensity(appConfig.interfaceDensity).overlayGapRows.toDouble)
      )

    def withRenderFpsTarget(target: RenderFpsTarget): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(renderFpsTarget = target))

    def withRenderDamageGranularity(granularity: RenderDamageGranularity): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(renderDamageGranularity = granularity))

    def withRenderBackend(backend: RenderBackendSetting): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(renderBackend = backend))

    def withRenderWayland(mode: WaylandRender): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(renderWayland = mode))

    def withOffscreenCursorSurfaces(choice: OffscreenCursorSurfaces): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(offscreenCursorSurfaces = choice))

    def withPaneHeaderStyle(style: PaneHeaderStyle): AppConfig =
      appConfig.withInterfaceConfig(appConfig.interfaceConfig.copy(paneHeaderStyle = style))

    def withPanelTitleStyle(style: PanelTitleStyle): AppConfig =
      appConfig.withInterfaceConfig(appConfig.interfaceConfig.copy(panelTitleStyle = style))

    def withStartPageStyle(style: StartPageStyle): AppConfig =
      appConfig.withInterfaceConfig(appConfig.interfaceConfig.copy(startPage = style))

    def withFileNamePlaces(change: FileNamePlaces => FileNamePlaces): AppConfig =
      appConfig.withInterfaceConfig(
        appConfig.interfaceConfig.copy(fileNamePlaces = change(appConfig.interfaceConfig.fileNamePlaces))
      )

    def withNoticePlacement(placement: NoticePlacement): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(noticePlacement = placement))

    def withNoticeTint(tint: NoticeTint): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(noticeTint = tint))

    def withNoticeAccentBar(enabled: Boolean): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(noticeAccentBar = enabled))

    def withContextMenuContents(contents: ContextMenuContents): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(contextMenuContents = contents))

    def withContextMenuDividers(enabled: Boolean): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(contextMenuDividers = enabled))

    def withLineNumberDivider(divider: LineNumberDivider): AppConfig =
      appConfig.withSurfaceConfig(appConfig.surfaceConfig.copy(lineNumberDivider = divider))

    def withExplorerOpenMode(mode: ExplorerOpenMode): AppConfig =
      appConfig.withInputConfig(appConfig.inputConfig.copy(explorerOpenMode = mode))

    def withPrimarySelection(enabled: Boolean): AppConfig =
      appConfig.withInputConfig(appConfig.inputConfig.copy(primarySelection = enabled))

    /** One line is the least a notch can usefully move; the upper bound keeps a mis-typed value from turning a notch
      * into a jump across the document.
      */
    def withWheelScrollLines(lines: Int): AppConfig =
      appConfig.withInputConfig(appConfig.inputConfig.copy(wheelScrollLines = AppConfig.clampWheelScrollLines(lines)))
