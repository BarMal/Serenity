package com.serenity.config

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{
  ContextMenuContents,
  LaunchBehaviour,
  MotionSetting,
  StatusLineColors,
  StatusLinePlacement,
  StatusSegment,
  ThemeFollowConfig
}
import com.serenity.keystroke.{InputKey, Modifier}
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
import com.serenity.ui.theme.{DropCapColour, HeadingColour}
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The config format's two halves -- the text `ConfigManager` writes and the parser that reads it back -- are
  * hand-maintained and were held to each other by nothing at all, so a setting could be added to [[AppConfig]], given a
  * settings-surface row, and still never survive a restart. Nine had.
  *
  * These are the tests that hold them together: everything the key schema says the format understands must actually be
  * written, everything written must parse, and a config with every field moved off its default must come back
  * unchanged.
  */
class ConfigRoundTripSpec extends AnyFlatSpec with Matchers:

  /** Alias keys differ only in `.` versus `_` between words (`editor.word_wrap` / `display.word.wrap`), so a written
    * file only has to carry one spelling of each. Collapsing both separators is what makes "is this key covered?" a
    * question about the setting rather than about which spelling the writer happened to pick.
    */
  private def keyClass(key: String): String = key.replace(".", "").replace("_", "").toLowerCase

  private def savedText(config: AppConfig): String =
    val file = TestTemp.file("serenity-config-round-trip", ".conf")
    try
      ConfigManagerTestSupport.saveConfig(config, file) shouldBe true
      Files.readString(file)
    finally Files.deleteIfExists(file): Unit

  private def savedAndReloaded(config: AppConfig): AppConfig =
    val file = TestTemp.file("serenity-config-round-trip", ".conf")
    try
      ConfigManagerTestSupport.saveConfig(config, file) shouldBe true
      ConfigManagerTestSupport.loadConfig(Some(file.toString))
    finally Files.deleteIfExists(file): Unit

  /** The keys a saved file actually assigns, read off the text rather than through a parser -- these tests have to be
    * able to describe a file that does not parse.
    */
  private def writtenKeys(text: String): Set[String] =
    text.linesIterator
      .map(_.trim)
      .filterNot(line => line.isEmpty || line.startsWith("#"))
      .flatMap(line => line.split("=", 2).headOption)
      .map(_.trim.stripPrefix("\"").stripSuffix("\""))
      .filter(_.matches("[A-Za-z0-9_.]+"))
      .toSet

  /** Every field this suite knows how to move off its default. Anything reachable from the settings surface belongs
    * here: a setting missing from this list is a setting nothing checks the persistence of.
    */
  private val mutated: AppConfig = AppConfig.default
    .withSyntaxHighlighting(true)
    .withUnhighlightedCode(UnhighlightedCode.Muted)
    .withSmartPunctuation(true)
    .withLargeFilePolicy(LargeFilePolicy(warnAboveChars = 1234, toolingOffAboveChars = 5678, optimizations = false))
    .withIndentation(IndentationSettings(tabSize = 2, insertSpaces = false))
    .withLineNumbers(true)
    .withLineNumberLayout(
      LineNumberLayout(side = LineNumberSide.Both, marginLeft = Some(2), marginRight = 3, padding = Some(1))
    )
    .withPaneHeaders(true)
    .withCommentDisplayMode(CommentDisplayMode.Margin)
    .withWordWrap(false)
    .withVisualLineCursorNavigation(false)
    .withTypewriterScrolling(true)
    .withOffscreenCursorSurfaces(OffscreenCursorSurfaces.SummonCursor)
    .withNoticePlacement(NoticePlacement.Top)
    .withNoticeTint(NoticeTint.Strong)
    .withNoticeAccentBar(false)
    .withContextMenuDividers(false)
    .withContextMenuContents(ContextMenuContents.Full)
    .withLineNumberDivider(LineNumberDivider.Stripe)
    .withColumnMode(true)
    .withWrapColumn(WrapColumn.Cells(60))
    .withColumnGap(4)
    .withColumnCount(Some(5))
    .withFocusedTextBody(true)
    .withContextualToolbarEnabled(false)
    .withContextualToolbarDisplayMode(ToolbarDisplayMode.IconOnly)
    .withCommandRunnerVisibleRows(Some(11))
    .withCommandRunnerItemGapRows(Some(1.5))
    .withCommandRunnerCursorGapRows(Some(2.0))
    .withCommandRunnerShowKeyHints(false)
    .withSettingsGroupPreviews(true)
    .withPaletteResultCount(false)
    .withPaletteUnderlineMatches(false)
    .withPaletteSectionHeadings(false)
    .withPaletteRecentCount(3)
    .withPaletteInlineCompletion(true)
    .withMotion(MotionSetting.Reduced)
    .withPanelAnimation(false)
    .withOpeningZoom(true)
    .withCommandRunnerCursorPeekEnabled(true)
    .withCommandRunnerCursorPeekModifier(Modifier.Ctrl)
    .withCommandRunnerCursorPeekTapWindowMillis(300L)
    .withCommandRunnerCursorPeekPlacement(SurfacePlacement.AboveCursor)
    .withRenderFpsTarget(RenderFpsTarget.Fps30)
    .withRenderDamageGranularity(RenderDamageGranularity.Cells)
    .withRenderBackend(RenderBackendSetting.Skia)
    .withRenderWayland(WaylandRender.XWayland)
    .withRenderSkiaVsync(true)
    .withRenderSkiaFrames(SkiaFrames.Picture)
    .withRendererFrameStateCacheCapacity(96)
    .withFrameTiming(true)
    .withLatencyTrace(true)
    .withMemoryCompaction(false)
    .withStartupWarmUp(false)
    .withScrollbar(true)
    .withTabStrip(TabStripMode.Auto)
    .withTabMaxWidth(40)
    .withUiLayout(UiLayout.Conventional)
    .withDiagnosticHighlightBlendWeight(0.2)
    .withCursorMode(CursorMode.Steady)
    .withChapterGhosts(false)
    .withAnalysisDebounceMillis(450L)
    .withOutlineDebounceMillis(350L)
    .withFindLiveSearch(false)
    .withFindSettleDelayMillis(600L)
    .withCursorBlinkTimeoutMillis(4000L)
    .withStatusLineSegments(List(StatusSegment.Position, StatusSegment.WordCount))
    .withStatusLinePlacement(StatusLinePlacement.Floating)
    .withMarkdownViewMode(MarkdownViewMode.SplitPreview)
    .withMarkdownLiveInTerminal(true)
    .withDefaultDocumentMode(DefaultDocumentMode.Markdown)
    .withWordGoal(Some(50000))
    .withWordsToday(WordsTodayCount.Added)
    .withDayStart(DayStartMode.Idle)
    .withDayStartIdleHours(6)
    .withCommentAuthor(Some("Ada Lovelace"))
    .withDropCapsEnabled(false)
    .withDropCapGapEm(1.25f)
    .withDropCapColour(DropCapColour.Fixed(RenderColor.fromRgba(0x12, 0x34, 0x56)))
    .withAutoSaveMode(AutoSaveMode.OnFocusChange)
    .withAutoSaveDelayMillis(2500L)
    .withLaunchBehaviour(LaunchBehaviour.LastSession)
    .withAppMode(AppMode.Prose)
    .withShowAllSettingsRegardlessOfMode(true)
    .withInterfaceDensity(InterfaceDensity.Compact)
    .withUiElementGap(Some(2.0))
    .withUiOutlineThicknessPx(3)
    .withUiCornerRadiusPx(20)
    .withDockedCornerStyle(DockedCornerStyle.Flush)
    .withPaneHeaderCorners(PaneHeaderCorners.Square)
    .withPaneHeaderStyle(PaneHeaderStyle.Filled)
    .withPanelTitleStyle(PanelTitleStyle.Plain)
    .withStartPageStyle(StartPageStyle.Plain)
    .withListRows(ListRows.OneLine)
    .withFileNamePlaces(_ => FileNamePlaces(paneHeader = false, tab = false, windowTitle = false))
    .withReadoutEnabled(true)
    .withReadoutRestMillis(900L)
    .withFileDialogMode(FileDialogMode.Swing)
    .withThemeFollowConfig(
      ThemeFollowConfig(followSystem = true, lightTheme = "paper", darkTheme = "ink", highContrastTheme = "contrast")
    )
    .withTextAreaLeftInset(12.0)
    .withTextAreaRightInset(13.0)
    .withTextAreaTopInset(4.0)
    .withTextAreaBottomInset(5.0)
    .withMinimumPaneWidth(24)
    .withWindowChromeMode(WindowChromeMode.Native)
    .withMenuBarMode(MenuBarMode.Visible)
    .withMenuLetterUnderline(MenuLetterUnderline.Always)
    .withSummon(
      SummonConfig(
        modifiers = Set(Modifier.Ctrl, Modifier.Alt),
        lock = HotkeyTrigger(InputKey.Enter, None, Set.empty),
        letters = Map(ChromeElement.LineNumbers -> 'x', ChromeElement.PaneHeaders -> 'z')
      )
    )
    .withFontConfig(
      FontConfig(
        codeFontFamily = "Iosevka",
        textFontFamily = "Charter",
        uiFontFamily = "Inter",
        fontSize = 15.0f,
        textFontSize = 16.0f,
        uiFontSize = 13.0f,
        enableLigatures = false,
        textLigatures = false,
        uiLigatures = true,
        textScaleMode = FontLoader.TextScaleMode.Manual,
        textScaleMultiplier = 1.25,
        fallbackFamilies = List("Noto Sans CJK JP", "Symbola"),
        previousSizes = Some(FontSizes(30.0f, 15.0f, 13.0f))
      )
    )
    .withCursorColors(
      CursorColorConfig(
        active = Some(RenderColor.fromRgba(0x11, 0x22, 0x33)),
        inactive = Some(RenderColor.fromRgba(0x44, 0x55, 0x66))
      )
    )
    .withStatusLineColors(
      StatusLineColors(
        foreground = Some(RenderColor.fromRgba(0x77, 0x88, 0x99)),
        background = Some(RenderColor.fromRgba(0xaa, 0xbb, 0xcc)),
        backgroundAlpha = Some(0.5)
      )
    )
    .withSpellCheck(
      SpellCheckConfig(
        enabled = false,
        languages = List("en", "fr"),
        dictionaryPaths = List("/tmp/words.dic"),
        additionalWords = List("Serenity", "scalafix")
      )
    )
    .withWrapColumn(WrapColumn.Ch(72))
    .withPreferredWindowSize(PreferredWindowSize(1280, 800))
    .withWheelScrollLines(5)
    .withExplorerOpenMode(ExplorerOpenMode.Preview)
    .withPrimarySelection(false)
    .withPanelEscapeTarget(AppMode.Code, PanelEscapeTarget.Previous)
    .withPanelEscapeTarget(AppMode.Prose, PanelEscapeTarget.Previous)
    .withHotkeyConfig(HotkeyConfig().withCommandBinding("toggle-line-numbers", "ctrl+alt+l"))
    .withExportTypography(
      ExportTypographyConfig(
        paper = com.serenity.manuscript.PaperSize.A4,
        fontSize = Some(11.5f),
        lineSpacing = Some(1.5),
        margin = Some(54f),
        firstLineIndent = Some(18f)
      )
    )
    .withExportTypography(
      ExportTypographyConfig(
        paper = com.serenity.manuscript.PaperSize.A4,
        fontSize = Some(11.5f),
        lineSpacing = Some(1.5),
        margin = Some(54f),
        firstLineIndent = Some(18f)
      )
    )
    .withHeadingsConfig(
      HeadingsConfig(
        levels = Vector(
          HeadingLevelConfig(size = Some(2.5f), bold = Some(false)),
          HeadingLevelConfig(italic = Some(true), align = Some(ParagraphAlignment.Center)),
          HeadingLevelConfig(
            family = Some("Charter"),
            colour = Some(HeadingColour.Fixed(RenderColor.fromRgba(0x12, 0x34, 0x56, 0x78)))
          ),
          HeadingLevelConfig(align = Some(ParagraphAlignment.Right), spaceAfter = Some(0.5f), rule = Some(true)),
          HeadingLevelConfig(
            size = Some(1.25f),
            italic = Some(true),
            spaceBefore = Some(1.5f),
            underline = Some(true),
            colour = Some(HeadingColour.Muted)
          ),
          HeadingLevelConfig(
            bold = Some(false),
            align = Some(ParagraphAlignment.Justify),
            underline = Some(false),
            rule = Some(false)
          )
        ),
        colour = Some(HeadingColour.Text),
        damping = false,
        dampingThresholdPt = 36.0f
      )
    )
    .withOpeningsConfig(
      OpeningSettings(
        enabled = true,
        letterMode = LetterMode.Hybrid,
        hybridSinkLines = 5,
        smallCapsFirstLine = true,
        epigraphMarker = "motto",
        rules = OpeningRules(EpigraphRule.ExplicitOnly, SceneBreakRule.SmallCapsOnly, HandDropCapRule.OpeningWins)
      )
    )

  private def differences(path: String, before: Any, after: Any): List[String] =
    (before, after) match
      case (b: Product, a: Product) if b.getClass == a.getClass && b.productArity > 0 =>
        b.productElementNames
          .zip(b.productIterator.zip(a.productIterator))
          .flatMap { case (name, (bv, av)) => differences(if path.isEmpty then name else s"$path.$name", bv, av) }
          .toList
      case (b, a) if b == a => Nil
      case (b, a)           => List(s"$path: saved $b, loaded back $a")

  "a saved config" should "be valid HOCON, whatever the settings are" in {
    noException should be thrownBy ConfigFactory.parseString(savedText(mutated))
    noException should be thrownBy ConfigFactory.parseString(savedText(AppConfig.default))
  }

  /** Fields the round-trip fixture deliberately leaves at their defaults, with the reason. Everything else must be
    * moved off its default by `mutated`, so that adding a setting to [[AppConfig]] and forgetting to persist it fails
    * here rather than silently resetting on the user's next restart.
    */
  private val notExercised: Set[String] = Set(
    // `CursorMode` has a single value, so there is nothing to move it to. Older files naming `breathe` still load, as
    // blink (CursorConfigSpec).
    "cursorConfig.mode",
    // `TypographyPreset` has a single value until a serif face is bundled.
    "exportTypographyConfig.preset",
    // Keyed maps with their own dedicated specs (LspUserConfigSpec, HotkeyConfigSpec, FocusedKeymapConfigSpec) and
    // their own dynamic key prefixes in the schema.
    "languageToolsConfig.lspUserConfig.servers",
    "inputConfig.hotkeyConfig.overrides",
    "inputConfig.focusedKeymapConfig.editor.bindings",
    "inputConfig.focusedKeymapConfig.commandRunner.bindings",
    "inputConfig.focusedKeymapConfig.modal.bindings",
    "inputConfig.focusedKeymapConfig.panel.bindings",
    "inputConfig.focusedKeymapConfig.peek.bindings",
    // Records that the bindings were adjusted for a terminal at startup; it is a property of the running frontend,
    // never written to the file (HotkeyOverridesSpec).
    "inputConfig.hotkeyConfig.terminalAdjusted",
    // The summon lock is a single key pressed while the chord is held, so it never carries modifiers of its own
    // (`SummonConfig.parseLock` refuses any); the key itself is moved off its default in `mutated`.
    "inputConfig.summon.lock.modifiers",
    "inputConfig.hotkeyConfig.bindings"
  )

  private def leafValues(config: AppConfig): Map[String, Any] =
    def walk(path: String, value: Any): List[(String, Any)] =
      value match
        case product: Product if product.productArity > 0 && !product.isInstanceOf[Iterable[?]] =>
          product.productElementNames
            .zip(product.productIterator)
            .flatMap { case (name, element) => walk(if path.isEmpty then name else s"$path.$name", element) }
            .toList
        case other => List(path -> other)
    walk("", config).toMap

  it should "exercise every configurable field, so nothing can be added without being persisted" in {
    val defaults = leafValues(AppConfig.default)
    val changed  = leafValues(mutated)
    val untouched = defaults
      .collect {
        case (path, value) if changed.get(path).contains(value) && !notExercised.contains(path) => path
      }
      .toList
      .sorted

    withClue(
      "these config fields are left at their defaults by this suite's fixture, so nothing checks that they " +
        "survive a save and reload -- move them off their default in `mutated`, or record why not in " +
        s"`notExercised`:\n${untouched.mkString("\n")}\n"
    ) {
      untouched shouldBe empty
    }
  }

  it should "write only keys the format understands" in {
    val unknown = writtenKeys(savedText(mutated)).filterNot(ConfigKeySchema.isKnownKey).toList.sorted
    withClue(s"keys written but not in the schema: ${unknown.mkString(", ")}\n") {
      unknown shouldBe empty
    }
  }

  it should "come back unchanged when every setting is at its default" in {
    val lost = differences("", AppConfig.default, savedAndReloaded(AppConfig.default))
    withClue(s"${lost.size} field(s) lost:\n${lost.mkString("\n")}\n")(lost shouldBe empty)
  }

  it should "come back unchanged when every setting has been moved off its default" in {
    val lost = differences("", mutated, savedAndReloaded(mutated))
    withClue(s"${lost.size} field(s) lost:\n${lost.mkString("\n")}\n")(lost shouldBe empty)
  }

  it should "survive a cursor info bar with several segments, which needs quoting to stay parseable" in {
    val configured = AppConfig.default
      .withStatusLineSegments(
        List(StatusSegment.Position, StatusSegment.WordCount, StatusSegment.CharCount)
      )
      .withPaneHeaders(false)

    val reloaded = savedAndReloaded(configured)

    reloaded.statusLine.segments shouldBe configured.statusLine.segments
    // The bug this pins: the unquoted comma made the whole file unparseable, so every *other* setting reset too.
    reloaded.surfaceConfig.showPaneHeaders shouldBe false
  }

  it should "keep a text setting that reads as a number as the text it was written" in {
    val authors = List("4e9", "007", "1.50", "0x1F", "1e3")

    authors.foreach { author =>
      withClue(s"comment author $author: ") {
        savedAndReloaded(AppConfig.default.withCommentAuthor(Some(author))).documentConfig.commentAuthor shouldBe
          Some(author)
      }
    }
  }

  // -- An unreadable file --------------------------------------------------------------------------------------------

  "a config file that cannot be parsed" should "be kept aside rather than left to be overwritten by defaults" in {
    val file = TestTemp.file("serenity-unreadable-config", ".conf")
    Files.writeString(file, "editor.pane_headers = false\nthis is not = valid = hocon {\n")

    val preserved = ConfigManager.backUpConfig(file, java.time.Instant.now())

    preserved.map(Files.readString) shouldBe Some(Files.readString(file))
    preserved.map(_.getFileName.toString).exists(_.startsWith(file.getFileName.toString)) shouldBe true
    preserved.foreach(Files.deleteIfExists(_): Unit)
    Files.deleteIfExists(file): Unit
  }

  it should "report itself as a load failure rather than quietly returning defaults" in {
    val file = TestTemp.file("serenity-unreadable-config", ".conf")
    // What older versions wrote: a quoted key (so the legacy line-based reader declines the file) alongside the
    // unquoted comma that makes it invalid HOCON. Every setting in such a file was silently replaced by defaults.
    Files.writeString(
      file,
      """"editor.word_wrap" = false
        |"cursor.info_bar" = position,word_count
        |cursor.info_bar.placement = floating
        |""".stripMargin
    )

    val outcome = ConfigManager.loadConfigResultIO(Some(file.toString)).unsafeRunSync()

    outcome.isLeft shouldBe true
    Files.deleteIfExists(file): Unit
  }
