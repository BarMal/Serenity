package com.serenity.command

import com.serenity.config.*
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.TextScaleMode

object CommandRunnerOptionSelections:

  def default(
    config: AppConfig,
    fontFamilies: FontLoader.FontFamilyCatalog = FontLoader.FontFamilyCatalog.system
  ): Map[String, Int] =
    val editorConfig        = config.editorConfig
    val surfaceConfig       = config.surfaceConfig
    val cursorConfig        = config.cursorConfig
    val documentConfig      = config.documentConfig
    val interfaceConfig     = config.interfaceConfig
    val languageToolsConfig = config.languageToolsConfig

    Map(
      "render-fps"                 -> renderFpsTargetIndex(surfaceConfig.renderFpsTarget),
      "render-damage-granularity"  -> renderDamageGranularityIndex(surfaceConfig.renderDamageGranularity),
      "render-backend"             -> renderBackendIndex(surfaceConfig.renderBackend),
      "render-wayland"             -> renderWaylandIndex(surfaceConfig.renderWayland),
      "cursor-mode"                -> cursorModeIndex(cursorConfig.mode),
      "status-placement"           -> statusPlacementIndex(config.statusLine.placement),
      "status-position"            -> enabledIndex(config.statusLine.segments.contains(StatusSegment.Position)),
      "status-title"               -> enabledIndex(config.statusLine.segments.contains(StatusSegment.Title)),
      "status-language"            -> enabledIndex(config.statusLine.segments.contains(StatusSegment.Language)),
      "status-mode"                -> enabledIndex(config.statusLine.segments.contains(StatusSegment.Mode)),
      "status-word-count"          -> enabledIndex(config.statusLine.segments.contains(StatusSegment.WordCount)),
      "status-char-count"          -> enabledIndex(config.statusLine.segments.contains(StatusSegment.CharCount)),
      "status-reading-time"        -> enabledIndex(config.statusLine.segments.contains(StatusSegment.ReadingTime)),
      "status-word-goal"           -> enabledIndex(config.statusLine.segments.contains(StatusSegment.WordGoal)),
      "status-words-today"         -> enabledIndex(config.statusLine.segments.contains(StatusSegment.WordsToday)),
      "status-line-ending"         -> enabledIndex(config.statusLine.segments.contains(StatusSegment.LineEnding)),
      "status-indentation"         -> enabledIndex(config.statusLine.segments.contains(StatusSegment.Indentation)),
      "interface-density"          -> interfaceDensityIndex(interfaceConfig.density),
      "window-chrome"              -> windowChromeModeIndex(config.windowChromeMode),
      "ui-layout"                  -> uiLayoutIndex(config.uiLayout),
      "menu-bar"                   -> menuBarModeIndex(config.menuBarMode),
      "docked-corner-style"        -> dockedCornerStyleIndex(interfaceConfig.dockedCornerStyle),
      "pane-header-corners"        -> paneHeaderCornersIndex(interfaceConfig.paneHeaderCorners),
      "markdown-view"              -> markdownViewModeIndex(documentConfig.markdownViewMode),
      "default-document-mode"      -> defaultDocumentModeIndex(documentConfig.defaultMode),
      "drop-caps-enabled"          -> enabledIndex(documentConfig.dropCapsEnabled),
      "markdown-live-in-terminal"  -> enabledIndex(documentConfig.markdownLiveInTerminal),
      "auto-save-mode"             -> autoSaveModeIndex(config.autoSaveConfig.mode),
      "on-launch"                  -> LaunchBehaviour.values.indexOf(config.launchBehaviour),
      "follow-system-theme"        -> enabledIndex(config.themeFollowConfig.followSystem),
      "spellcheck-enabled"         -> enabledIndex(languageToolsConfig.spellCheck.enabled),
      "app-mode"                   -> appModeIndex(config.appMode),
      "settings-show-all"          -> enabledIndex(config.showAllSettingsRegardlessOfMode),
      "panel-escape-code"          -> panelEscapeTargetIndex(config.inputConfig.panelEscapeReturnsTo.code),
      "panel-escape-prose"         -> panelEscapeTargetIndex(config.inputConfig.panelEscapeReturnsTo.prose),
      "line-numbers"               -> enabledIndex(surfaceConfig.showLineNumbers),
      "line-number-side"           -> lineNumberSideIndex(surfaceConfig.lineNumberLayout.side),
      "line-wrap"                  -> enabledIndex(surfaceConfig.wordWrapEnabled),
      "insert-spaces"              -> enabledIndex(config.indentation.insertSpaces),
      "visual-line-navigation"     -> enabledIndex(surfaceConfig.visualLineCursorNavigation),
      "typewriter-scrolling"       -> enabledIndex(surfaceConfig.typewriterScrollingEnabled),
      "focused-text-body"          -> enabledIndex(surfaceConfig.focusedTextBodyEnabled),
      "contextual-toolbar"         -> enabledIndex(surfaceConfig.contextualToolbarEnabled),
      "contextual-toolbar-display" -> contextualToolbarDisplayModeIndex(surfaceConfig.contextualToolbarDisplayMode),
      "command-runner-key-hints"   -> enabledIndex(surfaceConfig.commandRunnerShowKeyHints),
      "settings-group-previews"    -> enabledIndex(surfaceConfig.settingsGroupPreviews),
      "palette-result-count"       -> enabledIndex(surfaceConfig.paletteResultCount),
      "palette-underline-matches"  -> enabledIndex(surfaceConfig.paletteUnderlineMatches),
      "palette-section-headings"   -> enabledIndex(surfaceConfig.paletteSectionHeadings),
      "palette-inline-completion"  -> enabledIndex(surfaceConfig.paletteInlineCompletion),
      "palette-style"              -> PaletteStyle.values.indexOf(surfaceConfig.paletteStyle),
      "code-font"                  -> codeFontIndex(editorConfig.fontConfig.codeFontFamily, fontFamilies),
      "text-font"                  -> textFontIndex(editorConfig.fontConfig.textFontFamily, fontFamilies),
      "ui-font"                    -> uiFontIndex(editorConfig.fontConfig.uiFontFamily, fontFamilies),
      "text-scale-mode"            -> textScaleModeIndex(editorConfig.fontConfig.textScaleMode),
      "code-ligatures"             -> ligaturesIndex(editorConfig.fontConfig.codeLigatures),
      "text-ligatures"             -> ligaturesIndex(editorConfig.fontConfig.textLigatures),
      "ui-ligatures"               -> ligaturesIndex(editorConfig.fontConfig.uiLigatures)
    ) ++ CommandRunnerSettingsHeadingItems.selections(config.headingsConfig, fontFamilies)

  private def cursorModeIndex(mode: CursorMode): Int =
    mode match
      case CursorMode.Blink  => 0
      case CursorMode.Steady => 1

  private def statusPlacementIndex(placement: StatusLinePlacement): Int =
    placement match
      case StatusLinePlacement.Pinned   => 0
      case StatusLinePlacement.Floating => 1
      case StatusLinePlacement.Off      => 2

  private def interfaceDensityIndex(density: InterfaceDensity): Int =
    density match
      case InterfaceDensity.Compact     => 0
      case InterfaceDensity.Comfortable => 1
      case InterfaceDensity.Spacious    => 2

  private def lineNumberSideIndex(side: LineNumberSide): Int =
    side match
      case LineNumberSide.Left  => 0
      case LineNumberSide.Right => 1
      case LineNumberSide.Both  => 2

  private def windowChromeModeIndex(mode: WindowChromeMode): Int =
    mode match
      case WindowChromeMode.Auto         => 0
      case WindowChromeMode.Native       => 1
      case WindowChromeMode.NativeThemed => 2
      case WindowChromeMode.Custom       => 3

  private def uiLayoutIndex(layout: UiLayout): Int =
    layout match
      case UiLayout.Minimal      => 0
      case UiLayout.Conventional => 1

  private def dockedCornerStyleIndex(style: DockedCornerStyle): Int =
    style match
      case DockedCornerStyle.Floating => 0
      case DockedCornerStyle.Flush    => 1

  private def paneHeaderCornersIndex(corners: PaneHeaderCorners): Int =
    corners match
      case PaneHeaderCorners.Rounded => 0
      case PaneHeaderCorners.Square  => 1

  private def menuBarModeIndex(mode: MenuBarMode): Int =
    mode match
      case MenuBarMode.Hidden  => 0
      case MenuBarMode.Alt     => 1
      case MenuBarMode.Visible => 2

  private def renderFpsTargetIndex(target: RenderFpsTarget): Int =
    target match
      case RenderFpsTarget.Fps30    => 0
      case RenderFpsTarget.Fps60    => 1
      case RenderFpsTarget.Fps90    => 2
      case RenderFpsTarget.Fps120   => 3
      case RenderFpsTarget.Uncapped => 4

  private def renderDamageGranularityIndex(granularity: RenderDamageGranularity): Int =
    granularity match
      case RenderDamageGranularity.Rows  => 0
      case RenderDamageGranularity.Cells => 1

  private def renderBackendIndex(backend: RenderBackendSetting): Int =
    backend match
      case RenderBackendSetting.Auto       => 0
      case RenderBackendSetting.Skia       => 1
      case RenderBackendSetting.SkiaRaster => 2

  private def renderWaylandIndex(mode: WaylandRender): Int =
    mode match
      case WaylandRender.SkiaRaster => 0
      case WaylandRender.XWayland   => 1

  private def markdownViewModeIndex(mode: MarkdownViewMode): Int =
    mode match
      case MarkdownViewMode.Source       => 0
      case MarkdownViewMode.SplitPreview => 1
      case MarkdownViewMode.LivePreview  => 2
      case MarkdownViewMode.Read         => 3

  private def autoSaveModeIndex(mode: AutoSaveMode): Int =
    mode match
      case AutoSaveMode.Off            => 0
      case AutoSaveMode.AfterDelay     => 1
      case AutoSaveMode.OnFocusChange  => 2
      case AutoSaveMode.OnWindowChange => 3

  private def defaultDocumentModeIndex(mode: DefaultDocumentMode): Int =
    mode match
      case DefaultDocumentMode.PlainText => 0
      case DefaultDocumentMode.Markdown  => 1
      case DefaultDocumentMode.RichText  => 2

  private def appModeIndex(mode: AppMode): Int =
    mode match
      case AppMode.Code  => 0
      case AppMode.Prose => 1

  private def panelEscapeTargetIndex(target: PanelEscapeTarget): Int =
    target match
      case PanelEscapeTarget.Editor   => 0
      case PanelEscapeTarget.Previous => 1

  private def enabledIndex(enabled: Boolean): Int =
    if enabled then 0 else 1

  private def contextualToolbarDisplayModeIndex(mode: ToolbarDisplayMode): Int =
    mode match
      case ToolbarDisplayMode.IconOnly    => 0
      case ToolbarDisplayMode.TextOnly    => 1
      case ToolbarDisplayMode.IconAndText => 2

  private def codeFontIndex(family: String, fontFamilies: FontLoader.FontFamilyCatalog): Int =
    fontFamilies.monospace.indexOf(family) match
      case -1    => 0
      case index => index

  private def textFontIndex(family: String, fontFamilies: FontLoader.FontFamilyCatalog): Int =
    fontFamilies.text.indexOf(family) match
      case -1    => 0
      case index => index

  private def uiFontIndex(family: String, fontFamilies: FontLoader.FontFamilyCatalog): Int =
    fontFamilies.ui.indexOf(family) match
      case -1    => 0
      case index => index

  private def textScaleModeIndex(mode: TextScaleMode): Int =
    mode match
      case TextScaleMode.Auto   => 0
      case TextScaleMode.Manual => 1

  private def ligaturesIndex(enabled: Boolean): Int =
    if enabled then 0 else 1
