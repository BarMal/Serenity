package com.serenity.testkit

import com.serenity.config.*
import com.serenity.keystroke.Modifier
import com.serenity.richtext.ParagraphAlignment
import com.serenity.state.models.{IndentationSettings, LargeFilePolicy, SurfacePlacement}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontLoader, FontSizes}
import com.serenity.ui.openings.{
  EpigraphRule,
  HandDropCapRule,
  LetterMode,
  OpeningRules,
  OpeningSettings,
  SceneBreakRule
}
import com.serenity.ui.theme.{DropCapColour, HeadingColour, HeadingStyle}
import org.scalacheck.Gen

/** Generators over [[AppConfig]], for properties about the config file format.
  *
  * Values are drawn inside their own clamps (`AppConfig.clamp*`, `SurfaceConfig.normalized`, ...) so that `normalized`
  * is the identity on anything generated here. That keeps the round-trip property a plain equality --
  * `decode(encode(c)) == c` -- rather than an equality modulo a normalisation step, which would quietly excuse a codec
  * that lost precision or clamped on the way through.
  *
  * The keyed maps (hotkeys, focused keymaps, LSP server overrides) are left at their defaults: they have their own
  * codecs, their own dynamic key prefixes in `ConfigKeySchema`, and their own specs, and generating conflicting
  * bindings would test those rather than the settings format.
  */
object ConfigGenerators:

  private def double(min: Double, max: Double): Gen[Double] =
    Gen.choose(min, max).map(value => BigDecimal(value).setScale(3, BigDecimal.RoundingMode.HALF_UP).toDouble)

  private def oneOfEnum[A](values: Array[A]): Gen[A] = Gen.oneOf(values.toIndexedSeq)

  val genColor: Gen[RenderColor] =
    for
      red   <- Gen.choose(0, 255)
      green <- Gen.choose(0, 255)
      blue  <- Gen.choose(0, 255)
      alpha <- Gen.choose(0, 255)
    yield RenderColor.fromRgba(red, green, blue, alpha)

  /** Font families are written as plain strings, so they are where a quoting fault in the writer would show first:
    * spaces, quotes, backslashes and HOCON's own comment and substitution markers all have to survive.
    */
  val genFontFamily: Gen[String] =
    Gen.oneOf(
      Gen.const("Monaspace Neon"),
      Gen.const("JetBrains Mono, Nerd Font"),
      Gen.const("""Font "With" Quotes"""),
      Gen.const("""Back\slash"""),
      Gen.const("# not a comment"),
      Gen.const("${not.a.substitution}"),
      Gen.const("Ünïcödé Serif"),
      Gen.alphaStr.suchThat(_.nonEmpty)
    )

  val genFontConfig: Gen[FontConfig] =
    for
      codeFamily <- genFontFamily
      textFamily <- genFontFamily
      uiFamily   <- genFontFamily
      codeSize   <- double(8.0, 48.0).map(_.toFloat)
      textSize   <- double(8.0, 48.0).map(_.toFloat)
      uiSize     <- double(8.0, 48.0).map(_.toFloat)
      scaleMode  <- oneOfEnum(FontLoader.TextScaleMode.values)
      // The multiplier only means anything in manual mode: `FontConfig.resolvedTextScale` pins it to 1.0 under `Auto`
      // and `Off`, so any other pairing describes a config the application never holds.
      chosenMultiplier <- double(0.5, 3.0)
      multiplier = if scaleMode == FontLoader.TextScaleMode.Manual then chosenMultiplier else 1.0
      codeLigs         <- Gen.oneOf(true, false)
      textLigs         <- Gen.oneOf(true, false)
      uiLigs           <- Gen.oneOf(true, false)
      fallbackFamilies <- Gen.listOfN(2, genFontFamily).map(_.distinct)
      previousSizes <- Gen.option(
        for
          prose <- double(8.0, 48.0).map(_.toFloat)
          code  <- double(8.0, 48.0).map(_.toFloat)
          ui    <- double(8.0, 48.0).map(_.toFloat)
        yield FontSizes(prose, code, ui)
      )
    yield FontConfig(
      codeFontFamily = codeFamily,
      textFontFamily = textFamily,
      uiFontFamily = uiFamily,
      fontSize = codeSize,
      textFontSize = textSize,
      uiFontSize = uiSize,
      textScaleMode = scaleMode,
      textScaleMultiplier = multiplier,
      enableLigatures = codeLigs,
      textLigatures = textLigs,
      uiLigatures = uiLigs,
      fallbackFamilies = fallbackFamilies,
      previousSizes = previousSizes
    )

  val genEditorConfig: Gen[EditorConfig] =
    for
      fonts        <- genFontConfig
      paneWidth    <- Gen.choose(1, 200)
      tabSize      <- Gen.choose(IndentationSettings.MinTabSize, IndentationSettings.MaxTabSize)
      insertSpaces <- Gen.oneOf(true, false)
      liveSearch   <- Gen.oneOf(true, false)
      settleDelay  <- Gen.choose(0L, 5000L)
    yield EditorConfig(
      fontConfig = fonts,
      minimumPaneWidth = paneWidth,
      indentation = IndentationSettings(tabSize, insertSpaces),
      find = FindConfig(liveSearch, settleDelay)
    )

  val genLargeFilePolicy: Gen[LargeFilePolicy] =
    for
      warn          <- Gen.choose(1, 100000000)
      toolingOff    <- Gen.choose(1, 100000000)
      optimizations <- Gen.oneOf(true, false)
    yield LargeFilePolicy(warn, toolingOff, optimizations)

  val genSpellCheckConfig: Gen[SpellCheckConfig] =
    for
      enabled   <- Gen.oneOf(true, false)
      languages <- Gen.nonEmptyListOf(Gen.oneOf("en", "fr", "de", "en-gb")).map(_.distinct)
      paths     <- Gen.listOf(Gen.oneOf("/tmp/words.dic", "/usr/share/dict/words")).map(_.distinct)
      words     <- Gen.listOf(Gen.alphaStr.suchThat(_.nonEmpty)).map(_.distinct)
    yield SpellCheckConfig(enabled, languages, paths, words).normalized

  val genCursorConfig: Gen[CursorConfig] =
    for
      mode     <- oneOfEnum(CursorMode.values)
      active   <- Gen.option(genColor)
      inactive <- Gen.option(genColor)
      timeout  <- Gen.chooseNum(0L, 60000L)
    yield CursorConfig(mode, CursorColorConfig(active, inactive), timeout)

  private def genPoints(range: (Float, Float)): Gen[Option[Float]] =
    Gen.option(Gen.choose((range._1 * 2).toInt, (range._2 * 2).toInt).map(_ / 2f))

  val genExportTypographyConfig: Gen[ExportTypographyConfig] =
    for
      paper    <- oneOfEnum(com.serenity.manuscript.PaperSize.values)
      fontSize <- genPoints(ExportTypographyConfig.FontSizeRange)
      lineSpacing <- Gen.option(
        double(ExportTypographyConfig.LineSpacingRange._1, ExportTypographyConfig.LineSpacingRange._2)
      )
      margin          <- genPoints(ExportTypographyConfig.MarginRange)
      firstLineIndent <- genPoints(ExportTypographyConfig.FirstLineIndentRange)
    yield ExportTypographyConfig(
      paper = paper,
      fontSize = fontSize,
      lineSpacing = lineSpacing,
      margin = margin,
      firstLineIndent = firstLineIndent
    )

  private val genHeadingColour: Gen[HeadingColour] =
    Gen.oneOf(
      Gen.const(HeadingColour.Text),
      Gen.const(HeadingColour.Heading),
      genColor.map(HeadingColour.Fixed.apply)
    )

  private val genHeadingLevelConfig: Gen[HeadingLevelConfig] =
    for
      size   <- Gen.option(Gen.choose(2, 16).map(_ / 2f))
      bold   <- Gen.option(Gen.oneOf(true, false))
      italic <- Gen.option(Gen.oneOf(true, false))
      family <- Gen.option(Gen.oneOf("Charter", "Serif", "Inter"))
      colour <- Gen.option(genHeadingColour)
      align  <- Gen.option(oneOfEnum(ParagraphAlignment.values))
      before <- Gen.option(Gen.choose(0, 16).map(_ / 4f))
      after  <- Gen.option(Gen.choose(0, 16).map(_ / 4f))
    yield HeadingLevelConfig(size, bold, italic, family, colour, align, before, after)

  val genHeadingsConfig: Gen[HeadingsConfig] =
    for
      levels    <- Gen.listOfN(HeadingStyle.LevelCount, genHeadingLevelConfig).map(_.toVector)
      colour    <- Gen.option(Gen.oneOf(HeadingColour.Text, HeadingColour.Heading))
      damping   <- Gen.oneOf(true, false)
      threshold <- Gen.choose(HeadingsConfig.ThresholdRange._1.toInt, HeadingsConfig.ThresholdRange._2.toInt)
    yield HeadingsConfig(levels, colour, damping, threshold.toFloat)

  val genOpeningSettings: Gen[OpeningSettings] =
    for
      enabled   <- Gen.oneOf(true, false)
      letter    <- oneOfEnum(LetterMode.values)
      sink      <- Gen.choose(OpeningSettings.MinSinkLines, OpeningSettings.MaxSinkLines)
      smallCaps <- Gen.oneOf(true, false)
      marker    <- Gen.alphaNumStr.suchThat(_.nonEmpty)
      epigraph  <- oneOfEnum(EpigraphRule.values)
      scene     <- oneOfEnum(SceneBreakRule.values)
      hand      <- oneOfEnum(HandDropCapRule.values)
    yield OpeningSettings(enabled, letter, sink, smallCaps, marker, OpeningRules(epigraph, scene, hand))

  val genStatusLineConfig: Gen[StatusLineConfig] =
    for
      segments   <- Gen.someOf(StatusSegment.values.toIndexedSeq).map(_.toList)
      placement  <- oneOfEnum(StatusLinePlacement.values)
      foreground <- Gen.option(genColor)
      background <- Gen.option(genColor)
      alpha      <- Gen.option(double(0.0, 1.0))
    yield StatusLineConfig(segments, placement, StatusLineColors(foreground, background, alpha))

  val genWindowConfig: Gen[WindowConfig] =
    for
      chrome <- oneOfEnum(WindowChromeMode.values)
      // Above `PreferredWindowSize.normalized`'s own floor, so the generated value is one the application would keep.
      size <- Gen.option(for w <- Gen.choose(400, 4000); h <- Gen.choose(300, 4000) yield PreferredWindowSize(w, h))
    yield WindowConfig(chrome, size)

  private val genDropCapColour: Gen[DropCapColour] =
    Gen.oneOf(
      Gen.const(DropCapColour.Text),
      Gen.const(DropCapColour.Heading),
      Gen.const(DropCapColour.Accent),
      Gen.listOfN(3, Gen.choose(0, 255)).map(rgb => DropCapColour.Fixed(RenderColor.fromRgba(rgb(0), rgb(1), rgb(2))))
    )

  val genDocumentConfig: Gen[DocumentConfig] =
    for
      markdown  <- oneOfEnum(MarkdownViewMode.values)
      default   <- oneOfEnum(DefaultDocumentMode.values)
      goal      <- Gen.option(Gen.choose(1, 100000))
      today     <- oneOfEnum(WordsTodayCount.values)
      dayStart  <- oneOfEnum(DayStartMode.values)
      idleHours <- Gen.choose(1, 24)
      dropCaps  <- Gen.oneOf(true, false)
      ghosts    <- Gen.oneOf(true, false)
      analysis  <- Gen.chooseNum(0L, 5000L)
      outline   <- Gen.chooseNum(0L, 5000L)
      gap       <- Gen.choose(0, 8).map(quarters => quarters * 0.25f)
      capColour <- genDropCapColour
      live      <- Gen.oneOf(true, false)
      // "auto" and "default" are how the file spells no author, so they cannot be one.
      author <- Gen.option(
        Gen.alphaNumStr.suchThat(name => name.nonEmpty && !Set("auto", "default").contains(name.toLowerCase))
      )
    yield DocumentConfig(
      markdown,
      default,
      goal,
      today,
      dayStart,
      idleHours,
      dropCaps,
      author,
      ghosts,
      analysis,
      outline,
      gap,
      capColour,
      live
    )

  val genAutoSaveConfig: Gen[AutoSaveConfig] =
    for
      mode  <- oneOfEnum(AutoSaveMode.values)
      delay <- Gen.choose(AutoSaveConfig.MinDelayMillis, 600000L)
    yield AutoSaveConfig(mode, delay)

  val genAppModeConfig: Gen[AppModeConfig] =
    for
      mode    <- oneOfEnum(AppMode.values)
      showAll <- Gen.oneOf(true, false)
    yield AppModeConfig(mode, showAll)

  val genInterfaceConfig: Gen[InterfaceConfig] =
    for
      density     <- oneOfEnum(InterfaceDensity.values)
      gap         <- Gen.option(double(AppConfig.MinUiElementGap, AppConfig.MaxUiElementGap))
      thickness   <- Gen.choose(AppConfig.MinUiOutlineThicknessPx, AppConfig.MaxUiOutlineThicknessPx)
      radius      <- Gen.choose(AppConfig.MinUiCornerRadiusPx, AppConfig.MaxUiCornerRadiusPx)
      docked      <- oneOfEnum(DockedCornerStyle.values)
      header      <- oneOfEnum(PaneHeaderCorners.values)
      menuBar     <- oneOfEnum(MenuBarMode.values)
      letters     <- oneOfEnum(MenuLetterUnderline.values)
      fileDialog  <- oneOfEnum(FileDialogMode.values)
      layout      <- oneOfEnum(UiLayout.values)
      readout     <- Gen.oneOf(true, false)
      rest        <- Gen.choose(0L, 5000L)
      headerStyle <- Gen.oneOf(PaneHeaderStyle.values.toSeq)
      listRows    <- oneOfEnum(ListRows.values)
      inHeader    <- Gen.oneOf(true, false)
      onTab       <- Gen.oneOf(true, false)
      inTitle     <- Gen.oneOf(true, false)
      titleStyle  <- oneOfEnum(PanelTitleStyle.values)
      startPage   <- oneOfEnum(StartPageStyle.values)
    yield InterfaceConfig(
      density,
      gap,
      thickness,
      radius,
      docked,
      header,
      menuBar,
      letters,
      fileDialog,
      layout,
      ReadoutConfig(readout, rest),
      headerStyle,
      listRows,
      FileNamePlaces(inHeader, onTab, inTitle),
      titleStyle,
      startPage
    )

  val genThemeFollowConfig: Gen[ThemeFollowConfig] =
    val themeName = Gen.oneOf("light", "dark", "paper", "ink", "high-contrast", "solar")
    for
      follow       <- Gen.oneOf(true, false)
      light        <- themeName
      dark         <- themeName
      highContrast <- themeName
    yield ThemeFollowConfig(follow, light, dark, highContrast)

  private val genChords: Gen[SummonConfig] =
    for
      modifiers <- Gen.oneOf(
        Set(Modifier.Alt, Modifier.Shift),
        Set(Modifier.Ctrl, Modifier.Alt),
        Set(Modifier.Meta, Modifier.Shift)
      )
      lock <- Gen
        .oneOf("space", "enter", "tab", "backspace", "g")
        .map(SummonConfig.parseLock)
        .map(_.getOrElse(SummonConfig.DefaultLock))
      letters <- Gen.pick(ChromeElement.values.length, "qwxyz".toList).map(_.toList)
      chosen  <- Gen.listOfN(ChromeElement.values.length, Gen.oneOf(true, false))
    yield ChromeElement.values.toList
      .zip(letters.zip(chosen))
      .foldLeft(SummonConfig(modifiers = modifiers, lock = lock, letters = Map.empty)) {
        case (config, (element, (letter, keep))) => config.withLetter(element, Option.when(keep)(letter))
      }

  /** Chords no default hotkey or keymap takes on any platform, one letter to an element, so that loading the config
    * file back settles nothing wherever the test runs and the round trip is the identity. Cmd+Shift+Z is redo on macOS
    * and nothing on Linux, so settling against one platform lets a chord through that another would drop.
    */
  val genSummonConfig: Gen[SummonConfig] =
    genChords.suchThat { summon =>
      List("linux", "Mac OS X", "Windows 11").forall(osName =>
        summon.settled(HotkeyConfig.forOs(osName), FocusedKeymapConfig())._2.isEmpty
      )
    }

  val genInputConfig: Gen[InputConfig] =
    for
      lines       <- Gen.choose(1, 50)
      codeEscape  <- oneOfEnum(PanelEscapeTarget.values)
      proseEscape <- oneOfEnum(PanelEscapeTarget.values)
      summon      <- genSummonConfig
      explorer    <- oneOfEnum(ExplorerOpenMode.values)
      primary     <- Gen.oneOf(true, false)
    yield InputConfig(
      wheelScrollLines = lines,
      panelEscapeReturnsTo = PerMode(codeEscape, proseEscape),
      summon = summon,
      explorerOpenMode = explorer,
      primarySelection = primary
    )

  private val genShare: Gen[Gutter] = double(0.0, 0.4).map(Gutter.Percent(_))

  private val genCells: Gen[Gutter] = Gen.choose(0, 30).map(Gutter.Cells(_))

  private val genAlongTheLine: Gen[Gutter] =
    Gen.frequency(4 -> genShare, 2 -> genCells, 2 -> Gen.choose(0, 20).map(Gutter.Ch(_)), 1 -> Gen.const(Gutter.Auto))

  private val genAcross: Gen[Gutter] = Gen.frequency(4 -> genShare, 2 -> genCells)

  val genTextAreaInsets: Gen[TextAreaInsets] =
    for
      left   <- genAlongTheLine
      right  <- genAlongTheLine
      top    <- genAcross
      bottom <- genAcross
    yield TextAreaInsets(left, right, top, bottom).normalized

  val genLineNumberLayout: Gen[LineNumberLayout] =
    for
      side        <- oneOfEnum(LineNumberSide.values)
      marginLeft  <- Gen.option(Gen.choose(0, LineNumberLayout.MaxCells))
      marginRight <- Gen.choose(0, LineNumberLayout.MaxCells)
      padding     <- Gen.option(Gen.choose(0, LineNumberLayout.MaxCells))
    yield LineNumberLayout(side, marginLeft, marginRight, padding)

  /** Surface settings that are independent of one another, constructed directly. */
  val genSurfaceConfig: Gen[SurfaceConfig] =
    for
      lineNumbers         <- Gen.oneOf(true, false)
      paneHeaders         <- Gen.oneOf(true, false)
      comments            <- oneOfEnum(CommentDisplayMode.values)
      wordWrap            <- Gen.oneOf(true, false)
      visualLineNav       <- Gen.oneOf(true, false)
      typewriterScrolling <- Gen.oneOf(true, false)
      offscreenSurfaces   <- oneOfEnum(OffscreenCursorSurfaces.values)
      noticePlacement     <- oneOfEnum(NoticePlacement.values)
      noticeTint          <- oneOfEnum(NoticeTint.values)
      noticeAccentBar     <- Gen.oneOf(true, false)
      menuDividers        <- Gen.oneOf(true, false)
      menuContents        <- oneOfEnum(ContextMenuContents.values)
      numberDivider       <- oneOfEnum(LineNumberDivider.values)
      focusedTextBody     <- Gen.oneOf(true, false)
      toolbar             <- Gen.oneOf(true, false)
      toolbarMode         <- oneOfEnum(ToolbarDisplayMode.values)
      visibleRows <- Gen.option(
        Gen.choose(AppConfig.MinCommandRunnerVisibleRows, AppConfig.MaxCommandRunnerVisibleRows)
      )
      itemGap <- Gen.option(
        double(AppConfig.MinCommandRunnerItemGapRows, AppConfig.MaxCommandRunnerItemGapRows)
      )
      cursorGap <- Gen.option(
        double(AppConfig.MinCommandRunnerCursorGapRows, AppConfig.MaxCommandRunnerCursorGapRows)
      )
      keyHints      <- Gen.oneOf(true, false)
      groupPreviews <- Gen.oneOf(true, false)
      resultCount   <- Gen.oneOf(true, false)
      underline     <- Gen.oneOf(true, false)
      headings      <- Gen.oneOf(true, false)
      completing    <- Gen.oneOf(true, false)
      motion        <- oneOfEnum(MotionSetting.values)
      animates      <- Gen.oneOf(true, false)
      zooms         <- Gen.oneOf(true, false)
      recentCount   <- Gen.choose(SurfaceConfig.MinPaletteRecentCount, SurfaceConfig.MaxPaletteRecentCount)
      peekEnabled   <- Gen.oneOf(true, false)
      peekModifier  <- oneOfEnum(Modifier.values)
      peekTapWindow <- Gen.choose(
        AppConfig.MinCommandRunnerCursorPeekTapWindowMillis,
        AppConfig.MaxCommandRunnerCursorPeekTapWindowMillis
      )
      // Above/below the cursor only (issue #1310: `SurfacePlacement.Corner` isn't a valid value for this cursor-peek
      // setting, and being a parameterized case, it also means `.values` is no longer generated for the enum).
      peekPlacement    <- oneOfEnum(Array(SurfacePlacement.AboveCursor, SurfacePlacement.BelowCursor))
      fpsTarget        <- oneOfEnum(RenderFpsTarget.values)
      damage           <- oneOfEnum(RenderDamageGranularity.values)
      backend          <- oneOfEnum(RenderBackendSetting.values)
      waylandRender    <- oneOfEnum(WaylandRender.values)
      skiaVsync        <- Gen.oneOf(true, false)
      skiaFrames       <- oneOfEnum(SkiaFrames.values)
      insets           <- genTextAreaInsets
      lineNumberLayout <- genLineNumberLayout
      frameStateCacheCapacity <- Gen.choose(
        AppConfig.MinRendererFrameStateCacheCapacity,
        AppConfig.MaxRendererFrameStateCacheCapacity
      )
      frameTiming  <- Gen.oneOf(true, false)
      latencyTrace <- Gen.oneOf(true, false)
      warmUp       <- Gen.oneOf(true, false)
      scrollbar    <- Gen.oneOf(true, false)
      tabStrip     <- oneOfEnum(TabStripMode.values)
      tabMaxWidth  <- Gen.choose(TabMaxWidth.Min, TabMaxWidth.Max)
      compaction   <- Gen.oneOf(true, false)
      diagnosticBlendWeight <- double(
        AppConfig.MinDiagnosticHighlightBlendWeight,
        AppConfig.MaxDiagnosticHighlightBlendWeight
      )
      columnMode  <- Gen.oneOf(true, false)
      columnGap   <- Gen.choose(0, 40)
      columnCount <- Gen.option(Gen.choose(1, 20))
      wrapColumn <- Gen.oneOf(
        Gen.const(WrapColumn.Edge),
        Gen.choose(WrapColumn.MinCells, WrapColumn.MaxCells).map(WrapColumn.Cells(_)),
        Gen.choose(WrapColumn.MinCh, WrapColumn.MaxCh).map(WrapColumn.Ch(_))
      )
    yield SurfaceConfig(
      showLineNumbers = lineNumbers,
      showPaneHeaders = paneHeaders,
      commentDisplayMode = comments,
      wordWrapEnabled = wordWrap,
      visualLineCursorNavigation = visualLineNav,
      typewriterScrollingEnabled = typewriterScrolling,
      offscreenCursorSurfaces = offscreenSurfaces,
      noticePlacement = noticePlacement,
      noticeTint = noticeTint,
      noticeAccentBar = noticeAccentBar,
      contextMenuDividers = menuDividers,
      contextMenuContents = menuContents,
      lineNumberDivider = numberDivider,
      focusedTextBodyEnabled = focusedTextBody,
      contextualToolbarEnabled = toolbar,
      contextualToolbarDisplayMode = toolbarMode,
      commandRunnerVisibleRows = visibleRows,
      commandRunnerItemGapRows = itemGap,
      commandRunnerCursorGapRows = cursorGap,
      commandRunnerShowKeyHints = keyHints,
      settingsGroupPreviews = groupPreviews,
      paletteResultCount = resultCount,
      paletteUnderlineMatches = underline,
      paletteSectionHeadings = headings,
      paletteRecentCount = recentCount,
      paletteInlineCompletion = completing,
      motion = motion,
      panelAnimation = animates,
      openingZoom = zooms,
      commandRunnerCursorPeekEnabled = peekEnabled,
      commandRunnerCursorPeekModifier = peekModifier,
      commandRunnerCursorPeekTapWindowMillis = peekTapWindow,
      commandRunnerCursorPeekPlacement = peekPlacement,
      renderFpsTarget = fpsTarget,
      renderDamageGranularity = damage,
      renderBackend = backend,
      renderWayland = waylandRender,
      renderSkiaVsync = skiaVsync,
      renderSkiaFrames = skiaFrames,
      textAreaInsets = insets,
      lineNumberLayout = lineNumberLayout,
      rendererFrameStateCacheCapacity = frameStateCacheCapacity,
      frameTimingEnabled = frameTiming,
      latencyTraceEnabled = latencyTrace,
      startupWarmUpEnabled = warmUp,
      scrollbarEnabled = scrollbar,
      tabStrip = tabStrip,
      tabMaxWidth = tabMaxWidth,
      memoryCompactionEnabled = compaction,
      diagnosticHighlightBlendWeight = diagnosticBlendWeight,
      columnModeEnabled = columnMode,
      columnGap = columnGap,
      columnCount = columnCount,
      wrapColumn = wrapColumn
    )

  val genAppConfig: Gen[AppConfig] =
    for
      editor           <- genEditorConfig
      surface          <- genSurfaceConfig
      cursor           <- genCursorConfig
      window           <- genWindowConfig
      document         <- genDocumentConfig
      interface        <- genInterfaceConfig
      themeFollow      <- genThemeFollowConfig
      input            <- genInputConfig
      syntax           <- Gen.oneOf(true, false)
      smartPunctuation <- Gen.oneOf(true, false)
      spell            <- genSpellCheckConfig
      largeFile        <- genLargeFilePolicy
      unhighlighted    <- Gen.oneOf(UnhighlightedCode.values.toList)
      appMode          <- genAppModeConfig
      status           <- genStatusLineConfig
      exportTypography <- genExportTypographyConfig
      headings         <- genHeadingsConfig
      openings         <- genOpeningSettings
      autoSave         <- genAutoSaveConfig
      launch           <- oneOfEnum(LaunchBehaviour.values)
    yield AppConfig(
      editorConfig = editor,
      inputConfig = input,
      surfaceConfig = surface,
      cursorConfig = cursor,
      windowConfig = window,
      documentConfig = document,
      interfaceConfig = interface,
      themeFollowConfig = themeFollow,
      languageToolsConfig = LanguageToolsConfig(
        syntaxHighlightingEnabled = syntax,
        spellCheck = spell,
        smartPunctuationEnabled = smartPunctuation,
        largeFile = largeFile,
        unhighlightedCode = unhighlighted
      ),
      appModeConfig = appMode,
      statusLine = status,
      exportTypographyConfig = exportTypography,
      headingsConfig = headings,
      openingsConfig = openings,
      autoSaveConfig = autoSave,
      launchBehaviour = launch
    )
