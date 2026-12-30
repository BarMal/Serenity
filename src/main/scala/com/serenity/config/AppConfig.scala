package com.serenity.config

import scala.concurrent.duration.{FiniteDuration, MILLISECONDS}

import com.serenity.keystroke.Modifier
import com.serenity.keystroke.events.Event
import com.serenity.lsp.config.LspUserConfig
import com.serenity.state.models.{IndentationSettings, LargeFilePolicy, SurfacePlacement}
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.openings.OpeningSettings
import com.serenity.ui.theme.{DropCapColour, DropCapGap, HeadingSettings}

/** Global application configuration */
final case class AppConfig(
    editorConfig: EditorConfig = EditorConfig(),
    inputConfig: InputConfig = InputConfig(),
    surfaceConfig: SurfaceConfig = SurfaceConfig(),
    cursorConfig: CursorConfig = CursorConfig(),
    windowConfig: WindowConfig = WindowConfig(),
    documentConfig: DocumentConfig = DocumentConfig(),
    interfaceConfig: InterfaceConfig = InterfaceConfig(),
    themeFollowConfig: ThemeFollowConfig = ThemeFollowConfig(),
    languageToolsConfig: LanguageToolsConfig = LanguageToolsConfig(),
    appModeConfig: AppModeConfig = AppModeConfig(),
    statusLine: StatusLineConfig = StatusLineConfig.default,
    exportTypographyConfig: ExportTypographyConfig = ExportTypographyConfig(),
    autoSaveConfig: AutoSaveConfig = AutoSaveConfig(),
    headingsConfig: HeadingsConfig = HeadingsConfig(),
    openingsConfig: OpeningSettings = OpeningSettings.default,
    launchBehaviour: LaunchBehaviour = LaunchBehaviour.StartPage
):

  /** Resolved once per config: the logical body is the prose size before any device scale, so a hi-DPI display never
    * tightens the headings.
    */
  lazy val headingSettings: HeadingSettings =
    headingsConfig.settings(editorConfig.fontConfig.logicalTextFontSize)

  /** The same settings for a terminal, where a level left on auto climbs the ladder and a rule can be drawn. */
  lazy val terminalHeadingSettings: HeadingSettings =
    headingsConfig.settings(editorConfig.fontConfig.logicalTextFontSize, terminal = true)

  /** The settings layout is given: which also depends on whether Markdown source is highlighted. */
  private[serenity] lazy val layoutHeadingSettings: HeadingSettings = laidOut(headingSettings)

  private[serenity] lazy val terminalLayoutHeadingSettings: HeadingSettings = laidOut(terminalHeadingSettings)

  private def laidOut(headings: HeadingSettings): HeadingSettings =
    if languageToolsConfig.syntaxHighlightingEnabled then headings.copy(highlightsSource = true) else headings

  def withHeadingsConfig(config: HeadingsConfig): AppConfig =
    copy(headingsConfig = config)

  def withOpeningsConfig(config: OpeningSettings): AppConfig =
    copy(openingsConfig = config.normalized)

  def withEditorConfig(config: EditorConfig): AppConfig =
    copy(editorConfig = config.normalized)

  def withLanguageToolsConfig(config: LanguageToolsConfig): AppConfig =
    copy(languageToolsConfig = config.normalized)

  def withExportTypography(config: ExportTypographyConfig): AppConfig =
    copy(exportTypographyConfig = config)

  def withInputConfig(config: InputConfig): AppConfig =
    copy(inputConfig = config)

  def withSurfaceConfig(config: SurfaceConfig): AppConfig =
    copy(surfaceConfig = config.normalized)

  def windowChromeMode: WindowChromeMode =
    windowConfig.chromeMode

  def preferredWindowSize: Option[PreferredWindowSize] =
    windowConfig.preferredSize

  def markdownViewMode: MarkdownViewMode =
    documentConfig.markdownViewMode

  /** The view mode layout restyles inline Markdown by. Multi-column pages lay out their own window of rows, which hides
    * no markers, so a page layout is laid out as source whatever the mode says.
    */
  def inlineMarkdownViewMode: MarkdownViewMode =
    if surfaceConfig.columnModeEnabled && surfaceConfig.wordWrapEnabled then MarkdownViewMode.Source
    else markdownViewMode

  def defaultDocumentMode: DefaultDocumentMode =
    documentConfig.defaultMode

  def appMode: AppMode =
    appModeConfig.mode

  def showAllSettingsRegardlessOfMode: Boolean =
    appModeConfig.showAllSettingsRegardlessOfMode

  /** Where Escape from a focused panel sends focus in the current app mode. */
  def panelEscapeTarget: PanelEscapeTarget =
    inputConfig.panelEscapeReturnsTo.forMode(appMode)

  def interfaceDensity: InterfaceDensity =
    interfaceConfig.density

  def fileDialogMode: FileDialogMode =
    interfaceConfig.fileDialog

  def uiElementGap: Option[Double] =
    interfaceConfig.elementGap

  def uiOutlineThicknessPx: Int =
    interfaceConfig.outlineThicknessPx

  def uiCornerRadiusPx: Int =
    interfaceConfig.cornerRadiusPx

  def dockedCornerStyle: DockedCornerStyle =
    interfaceConfig.dockedCornerStyle

  def paneHeaderCorners: PaneHeaderCorners =
    interfaceConfig.paneHeaderCorners

  def listRows: ListRows =
    interfaceConfig.listRows

  def menuBarMode: MenuBarMode =
    interfaceConfig.menuBar

  def menuLetterUnderline: MenuLetterUnderline =
    interfaceConfig.menuLetterUnderline

  def summon: SummonConfig =
    inputConfig.summon

  def uiLayout: UiLayout =
    interfaceConfig.layout

  def tabStripMode: TabStripMode =
    surfaceConfig.tabStrip

  def uiChromeScale: Double =
    editorConfig.fontConfig.uiChromeScale

  /** [[uiOutlineThicknessPx]] scaled by [[uiChromeScale]], so a panel border stays proportionate to the panel as the UI
    * font size changes (issue #1542); floored above zero since `BasicStroke` requires a positive width.
    */
  def scaledUiOutlineThicknessPx: Float =
    (uiOutlineThicknessPx * uiChromeScale).toFloat.max(0.5f)

  /** [[uiCornerRadiusPx]] scaled by [[uiChromeScale]] for the same reason as [[scaledUiOutlineThicknessPx]]: the radius
    * stays proportionate to the panel as the UI font size changes.
    */
  def scaledUiCornerRadiusPx: Int =
    math.round(uiCornerRadiusPx * uiChromeScale).toInt.max(0)

  /** Create a new config with syntax highlighting toggled */
  def withSyntaxHighlighting(enabled: Boolean): AppConfig =
    withLanguageToolsConfig(languageToolsConfig.copy(syntaxHighlightingEnabled = enabled))

  /** Create a new config with as-you-type smart punctuation (curly quotes, em dashes, ellipses) toggled */
  def unhighlightedCode: UnhighlightedCode = languageToolsConfig.unhighlightedCode

  def withUnhighlightedCode(style: UnhighlightedCode): AppConfig =
    withLanguageToolsConfig(languageToolsConfig.copy(unhighlightedCode = style))

  def withSmartPunctuation(enabled: Boolean): AppConfig =
    withLanguageToolsConfig(languageToolsConfig.copy(smartPunctuationEnabled = enabled))

  def withLargeFilePolicy(policy: LargeFilePolicy): AppConfig =
    withLanguageToolsConfig(languageToolsConfig.copy(largeFile = policy))

  def largeFiles: LargeFilePolicy = languageToolsConfig.largeFile

  def withHotkeyConfig(config: HotkeyConfig): AppConfig =
    withInputConfig(inputConfig.copy(hotkeyConfig = config))

  def withHotkeyOverride(action: HotkeyAction, binding: String): AppConfig =
    withInputConfig(inputConfig.copy(hotkeyConfig = inputConfig.hotkeyConfig.withBinding(action, binding)))

  def withHotkeyOverrideUnbindingConflicts(action: HotkeyAction, binding: String): AppConfig =
    withInputConfig(
      inputConfig.copy(hotkeyConfig = inputConfig.hotkeyConfig.withBindingUnbindingConflicts(action, binding))
    )

  def resetHotkeyOverride(action: HotkeyAction): AppConfig =
    withInputConfig(inputConfig.copy(hotkeyConfig = inputConfig.hotkeyConfig.resetBinding(action)))

  def withFocusedKeymapConfig(config: FocusedKeymapConfig): AppConfig =
    withInputConfig(inputConfig.copy(focusedKeymapConfig = config))

  def withKeymapBinding[A <: KeymapEventAction[E], E <: Event](
    group: KeymapGroup[A, E]
  )(action: A, binding: String): AppConfig =
    withInputConfig(
      inputConfig.copy(focusedKeymapConfig = inputConfig.focusedKeymapConfig.withBinding(group)(action, binding))
    )

  def withKeymapBindingUnbindingConflicts[A <: KeymapEventAction[E], E <: Event](
    group: KeymapGroup[A, E]
  )(action: A, binding: String): AppConfig =
    withInputConfig(
      inputConfig.copy(focusedKeymapConfig =
        inputConfig.focusedKeymapConfig.withBindingUnbindingConflicts(group)(action, binding)
      )
    )

  def resetKeymapBinding[A <: KeymapEventAction[E], E <: Event](group: KeymapGroup[A, E])(action: A): AppConfig =
    withInputConfig(
      inputConfig.copy(focusedKeymapConfig = inputConfig.focusedKeymapConfig.resetBinding(group)(action))
    )

  /** Create a new config with font configuration */
  def withFontConfig(config: FontConfig): AppConfig =
    withEditorConfig(editorConfig.copy(fontConfig = config))

  /** Create a new config with minimum pane width setting */
  def withMinimumPaneWidth(width: Int): AppConfig =
    withEditorConfig(editorConfig.copy(minimumPaneWidth = width))

  def withIndentation(settings: IndentationSettings): AppConfig =
    withEditorConfig(editorConfig.copy(indentation = settings))

  def indentation: IndentationSettings = editorConfig.indentation

  /** Create a new config with line numbers toggled */
  def withLineNumbers(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(showLineNumbers = enabled))

  /** Placement and spacing of the line-number counter (independent of interface density). Clamps margins/padding. */
  def withLineNumberLayout(layout: LineNumberLayout): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(lineNumberLayout = layout.normalized))

  def lineNumberLayout: LineNumberLayout =
    surfaceConfig.lineNumberLayout

  /** Show or hide the per-pane identity strip above editor content. */
  def withPaneHeaders(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(showPaneHeaders = enabled))

  /** Selects how document comments become visible: floating on-demand lens or persistent margin (#1222). */
  def withCommentDisplayMode(mode: CommentDisplayMode): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(commentDisplayMode = mode))

  def withScrollbar(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(scrollbarEnabled = enabled))

  def withTabStrip(mode: TabStripMode): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(tabStrip = mode))

  def withTabMaxWidth(value: Int): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(tabMaxWidth = value))

  /** Create a new config with word wrapping toggled */
  def withWordWrap(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(wordWrapEnabled = enabled))

  def withVisualLineCursorNavigation(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(visualLineCursorNavigation = enabled))

  def withTypewriterScrolling(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(typewriterScrollingEnabled = enabled))

  def withColumnMode(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(columnModeEnabled = enabled))

  def withColumnGap(cells: Int): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(columnGap = cells))

  def withColumnCount(count: Option[Int]): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(columnCount = count))

  def withFocusedTextBody(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(focusedTextBodyEnabled = enabled))

  def withWrapColumn(wrapColumn: WrapColumn): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(wrapColumn = wrapColumn))

  /** Show or hide the command runner's persistent key-hint footer row (issue #931, Stage 3). */
  def withCommandRunnerShowKeyHints(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(commandRunnerShowKeyHints = enabled))

  def withSettingsGroupPreviews(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(settingsGroupPreviews = enabled))

  /** Enable or disable the experimental cursor-peek prototype (off by default). */
  def withCommandRunnerCursorPeekEnabled(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(commandRunnerCursorPeekEnabled = enabled))

  def withCommandRunnerCursorPeekModifier(modifier: Modifier): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(commandRunnerCursorPeekModifier = modifier))

  def withCommandRunnerCursorPeekTapWindowMillis(millis: Long): AppConfig =
    withSurfaceConfig(
      surfaceConfig.copy(commandRunnerCursorPeekTapWindowMillis =
        AppConfig.clampCommandRunnerCursorPeekTapWindowMillis(millis)
      )
    )

  def withCommandRunnerCursorPeekPlacement(placement: SurfacePlacement): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(commandRunnerCursorPeekPlacement = placement))

  def withContextualToolbarEnabled(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(contextualToolbarEnabled = enabled))

  def withContextualToolbarDisplayMode(mode: ToolbarDisplayMode): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(contextualToolbarDisplayMode = mode))

  def withRendererFrameStateCacheCapacity(capacity: Int): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(rendererFrameStateCacheCapacity = capacity))

  def withRenderSkiaVsync(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(renderSkiaVsync = enabled))

  def withRenderSkiaFrames(frames: SkiaFrames): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(renderSkiaFrames = frames))

  def withFrameTiming(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(frameTimingEnabled = enabled))

  def withLatencyTrace(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(latencyTraceEnabled = enabled))

  def withStartupWarmUp(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(startupWarmUpEnabled = enabled))

  def withMemoryCompaction(enabled: Boolean): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(memoryCompactionEnabled = enabled))

  def withDiagnosticHighlightBlendWeight(weight: Double): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(diagnosticHighlightBlendWeight = weight))

  def cursorMode: CursorMode =
    cursorConfig.mode

  def cursorColors: CursorColorConfig =
    cursorConfig.colors

  def withCursorConfig(config: CursorConfig): AppConfig =
    copy(cursorConfig = config)

  def withCursorMode(mode: CursorMode): AppConfig =
    withCursorConfig(cursorConfig.copy(mode = mode))

  def withCursorColors(colors: CursorColorConfig): AppConfig =
    withCursorConfig(cursorConfig.copy(colors = colors))

  /** `None` when the caret blinks for as long as the window stays focused. */
  def cursorBlinkTimeout: Option[FiniteDuration] =
    Option.when(cursorConfig.blinkTimeoutMillis > 0L)(FiniteDuration(cursorConfig.blinkTimeoutMillis, MILLISECONDS))

  def withCursorBlinkTimeoutMillis(millis: Long): AppConfig =
    withCursorConfig(cursorConfig.copy(blinkTimeoutMillis = millis.max(0L)))

  def withStatusLine(config: StatusLineConfig): AppConfig =
    copy(statusLine =
      config.copy(colors =
        config.colors.copy(backgroundAlpha = config.colors.backgroundAlpha.map(StatusLineConfig.clampBackgroundAlpha))
      )
    )

  def withStatusLineSegments(segments: List[StatusSegment]): AppConfig =
    withStatusLine(statusLine.copy(segments = segments))

  def withStatusLinePlacement(placement: StatusLinePlacement): AppConfig =
    withStatusLine(statusLine.copy(placement = placement))

  def withoutStatusLine: AppConfig =
    withStatusLinePlacement(StatusLinePlacement.Off)

  def withStatusLineColors(colors: StatusLineColors): AppConfig =
    withStatusLine(statusLine.copy(colors = colors))

  def withWindowConfig(config: WindowConfig): AppConfig =
    copy(windowConfig = config.normalized)

  def withWindowChromeMode(mode: WindowChromeMode): AppConfig =
    withWindowConfig(windowConfig.copy(chromeMode = mode))

  def withDocumentConfig(config: DocumentConfig): AppConfig =
    copy(documentConfig = config)

  def withMarkdownViewMode(mode: MarkdownViewMode): AppConfig =
    withDocumentConfig(documentConfig.copy(markdownViewMode = mode))

  def withMarkdownLiveInTerminal(enabled: Boolean): AppConfig =
    withDocumentConfig(documentConfig.copy(markdownLiveInTerminal = enabled))

  /** Create a new config with the default mode used for new empty buffers. */
  def withDefaultDocumentMode(mode: DefaultDocumentMode): AppConfig =
    withDocumentConfig(documentConfig.copy(defaultMode = mode))

  /** Create a new config with the active document's word-count goal set (or cleared, via `None`). */
  def withWordGoal(goal: Option[Int]): AppConfig =
    withDocumentConfig(documentConfig.copy(wordGoal = goal))

  /** Create a new config with the name comments are written under set (or cleared, via `None`). */
  def withCommentAuthor(author: Option[String]): AppConfig =
    withDocumentConfig(documentConfig.copy(commentAuthor = author))

  /** The name a new comment or reply is written under: the configured one, else the operating system's user name. */
  def commentAuthor: String =
    documentConfig.commentAuthor.getOrElse(CommentAuthor.osUserName)

  def withChapterGhosts(enabled: Boolean): AppConfig =
    withDocumentConfig(documentConfig.copy(chapterGhosts = enabled))

  def analysisDebounce: FiniteDuration =
    FiniteDuration(documentConfig.analysisDebounceMillis, MILLISECONDS)

  def withAnalysisDebounceMillis(millis: Long): AppConfig =
    withDocumentConfig(documentConfig.copy(analysisDebounceMillis = millis.max(0L)))

  def outlineDebounce: FiniteDuration =
    FiniteDuration(documentConfig.outlineDebounceMillis, MILLISECONDS)

  def withOutlineDebounceMillis(millis: Long): AppConfig =
    withDocumentConfig(documentConfig.copy(outlineDebounceMillis = millis.max(0L)))

  /** Create a new config with the multi-line drop cap paragraph role's rendering enabled or disabled. */
  def withDropCapsEnabled(enabled: Boolean): AppConfig =
    withDocumentConfig(documentConfig.copy(dropCapsEnabled = enabled))

  /** The room beside a drop cap's glyph, in em of the body font, kept within what the config file accepts. */
  def withDropCapGapEm(gapEm: Float): AppConfig =
    withDocumentConfig(documentConfig.copy(dropCapGapEm = DropCapGap.clamped(gapEm)))

  def withDropCapColour(colour: DropCapColour): AppConfig =
    withDocumentConfig(documentConfig.copy(dropCapColour = colour))

  def withAutoSaveConfig(config: AutoSaveConfig): AppConfig =
    copy(autoSaveConfig = config)

  def withLaunchBehaviour(behaviour: LaunchBehaviour): AppConfig =
    copy(launchBehaviour = behaviour)

  def withAutoSaveMode(mode: AutoSaveMode): AppConfig =
    withAutoSaveConfig(autoSaveConfig.copy(mode = mode))

  def withAutoSaveDelayMillis(delayMillis: Long): AppConfig =
    withAutoSaveConfig(autoSaveConfig.copy(delayMillis = delayMillis))

  def withAppModeConfig(config: AppModeConfig): AppConfig =
    copy(appModeConfig = config)

  def withAppMode(mode: AppMode): AppConfig =
    withAppModeConfig(appModeConfig.copy(mode = mode))

  def withShowAllSettingsRegardlessOfMode(value: Boolean): AppConfig =
    withAppModeConfig(appModeConfig.copy(showAllSettingsRegardlessOfMode = value))

  def withPanelEscapeTarget(mode: AppMode, target: PanelEscapeTarget): AppConfig =
    withInputConfig(inputConfig.copy(panelEscapeReturnsTo = inputConfig.panelEscapeReturnsTo.updated(mode, target)))

  def withInterfaceConfig(config: InterfaceConfig): AppConfig =
    copy(interfaceConfig = config.normalized)

  def withInterfaceDensity(density: InterfaceDensity): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(density = density))

  def withFileDialogMode(mode: FileDialogMode): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(fileDialog = mode))

  def withUiElementGap(gap: Option[Double]): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(elementGap = gap))

  /** Records which layout the config sits on without moving any chrome. [[LayoutPreset.rebase]] is what changes the
    * layout of a running config; the config file reader needs this plain setter, since it has chosen the base itself.
    */
  def withUiLayout(layout: UiLayout): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(layout = layout))

  def withSummon(summon: SummonConfig): AppConfig =
    withInputConfig(inputConfig.copy(summon = summon))

  def withMenuBarMode(mode: MenuBarMode): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(menuBar = mode))

  def withMenuLetterUnderline(underline: MenuLetterUnderline): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(menuLetterUnderline = underline))

  def withUiOutlineThicknessPx(thickness: Int): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(outlineThicknessPx = thickness))

  def withUiCornerRadiusPx(radius: Int): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(cornerRadiusPx = radius))

  def withDockedCornerStyle(style: DockedCornerStyle): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(dockedCornerStyle = style))

  def withPaneHeaderCorners(corners: PaneHeaderCorners): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(paneHeaderCorners = corners))

  def withListRows(rows: ListRows): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(listRows = rows))

  def withReadoutEnabled(enabled: Boolean): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(readout = interfaceConfig.readout.copy(enabled = enabled)))

  def withReadoutRestMillis(millis: Long): AppConfig =
    withInterfaceConfig(interfaceConfig.copy(readout = interfaceConfig.readout.copy(restMillis = millis)))

  def withThemeFollowConfig(config: ThemeFollowConfig): AppConfig =
    copy(themeFollowConfig = config)

  def withTextAreaInsets(insets: TextAreaInsets): AppConfig =
    withSurfaceConfig(surfaceConfig.copy(textAreaInsets = insets))

  def withTextAreaLeft(gutter: Gutter): AppConfig =
    withTextAreaInsets(surfaceConfig.textAreaInsets.copy(left = gutter))

  def withTextAreaRight(gutter: Gutter): AppConfig =
    withTextAreaInsets(surfaceConfig.textAreaInsets.copy(right = gutter))

  def withTextAreaTop(gutter: Gutter): AppConfig =
    withTextAreaInsets(surfaceConfig.textAreaInsets.copy(top = gutter))

  def withTextAreaBottom(gutter: Gutter): AppConfig =
    withTextAreaInsets(surfaceConfig.textAreaInsets.copy(bottom = gutter))

  /** A side as a share of the width, which is what dragging an edge and the settings dialog set. */
  def withTextAreaLeftInset(share: Double): AppConfig   = withTextAreaLeft(Gutter.Percent(share))
  def withTextAreaRightInset(share: Double): AppConfig  = withTextAreaRight(Gutter.Percent(share))
  def withTextAreaTopInset(share: Double): AppConfig    = withTextAreaTop(Gutter.Percent(share))
  def withTextAreaBottomInset(share: Double): AppConfig = withTextAreaBottom(Gutter.Percent(share))

  def withPreferredWindowSize(size: PreferredWindowSize): AppConfig =
    withWindowConfig(windowConfig.copy(preferredSize = Some(size.normalized)))

  def withLspUserConfig(config: LspUserConfig): AppConfig =
    withLanguageToolsConfig(languageToolsConfig.copy(lspUserConfig = config))

  def withSpellCheck(config: SpellCheckConfig): AppConfig =
    withLanguageToolsConfig(languageToolsConfig.copy(spellCheck = config))

object AppConfig:

  val MinUiElementGap: Double                   = 0.0
  val MaxUiElementGap: Double                   = 8.0
  val MinUiOutlineThicknessPx: Int              = 1
  val MaxUiOutlineThicknessPx: Int              = 8
  val MinUiCornerRadiusPx: Int                  = 0
  val MaxUiCornerRadiusPx: Int                  = 32
  val MinCommandRunnerVisibleRows: Int          = 1
  val MaxCommandRunnerVisibleRows: Int          = 20
  val MinCommandRunnerItemGapRows: Double       = 0.0
  val MaxCommandRunnerItemGapRows: Double       = 8.0
  val MinCommandRunnerCursorGapRows: Double     = 0.0
  val MaxCommandRunnerCursorGapRows: Double     = 8.0
  val MinDiagnosticHighlightBlendWeight: Double = 0.0
  val MaxDiagnosticHighlightBlendWeight: Double = 1.0
  // Wide enough to allow a deliberately slow "hold" feel while still rejecting nonsensical (near-zero or
  // multi-second) values; 200 (the default, matching `ModifierTapDetector.WindowMillis`) sits well inside it.
  val MinCommandRunnerCursorPeekTapWindowMillis: Long = 50L
  val MaxCommandRunnerCursorPeekTapWindowMillis: Long = 2000L
  // Lower bound keeps RendererFrameState's caches usefully sized even at their floor; upper bound is a sanity
  // ceiling against a fat-fingered config value, not a meaningful capacity anyone would actually want (see #1433).
  val MinRendererFrameStateCacheCapacity: Int = 8
  val MaxRendererFrameStateCacheCapacity: Int = 4096

  def clampUiElementGap(gap: Double): Double =
    if gap.isFinite then gap.max(MinUiElementGap).min(MaxUiElementGap) else MinUiElementGap

  def clampUiOutlineThicknessPx(thickness: Int): Int =
    thickness.max(MinUiOutlineThicknessPx).min(MaxUiOutlineThicknessPx)

  def clampUiCornerRadiusPx(radius: Int): Int =
    radius.max(MinUiCornerRadiusPx).min(MaxUiCornerRadiusPx)

  def clampWheelScrollLines(lines: Int): Int =
    lines.max(1).min(50)

  def clampCommandRunnerVisibleRows(rows: Int): Int =
    rows.max(MinCommandRunnerVisibleRows).min(MaxCommandRunnerVisibleRows)

  def clampCommandRunnerItemGapRows(rows: Double): Double =
    if rows.isFinite then rows.max(MinCommandRunnerItemGapRows).min(MaxCommandRunnerItemGapRows)
    else MinCommandRunnerItemGapRows

  def clampCommandRunnerCursorGapRows(rows: Double): Double =
    if rows.isFinite then rows.max(MinCommandRunnerCursorGapRows).min(MaxCommandRunnerCursorGapRows)
    else MinCommandRunnerCursorGapRows

  def clampCommandRunnerCursorPeekTapWindowMillis(millis: Long): Long =
    millis.max(MinCommandRunnerCursorPeekTapWindowMillis).min(MaxCommandRunnerCursorPeekTapWindowMillis)

  def clampRendererFrameStateCacheCapacity(capacity: Int): Int =
    capacity.max(MinRendererFrameStateCacheCapacity).min(MaxRendererFrameStateCacheCapacity)

  def clampDiagnosticHighlightBlendWeight(weight: Double): Double =
    if weight.isFinite then weight.max(MinDiagnosticHighlightBlendWeight).min(MaxDiagnosticHighlightBlendWeight)
    else MinDiagnosticHighlightBlendWeight

  /** What the app ships with: the minimal layout.
    *
    * Only the settings that differ from their own field's default belong anywhere but [[LayoutPreset]]. Restating one
    * that already matches hides which of the two is the real answer -- four of these used to, and telling them apart
    * meant reading both. `ConfigRegistry.defaults` lists every setting's default, and `docs/default-config.conf` is
    * generated from it.
    */
  val default: AppConfig = LayoutPreset.base(UiLayout.Minimal)

  /** The chrome earlier builds showed: line numbers, pane headers, a pinned status bar, the tab strip and a scrollbar.
    * Specs that need chrome on, and the built-in workspace presets, start from this.
    */
  lazy val conventional: AppConfig = LayoutPreset.base(UiLayout.Conventional)
