package com.serenity

import com.serenity.command.CommandRunnerOptionSelections
import com.serenity.config.*
import com.serenity.config.AppConfigOps.*
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.TextScaleMode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CommandRunnerOptionSelectionsSpec extends AnyFlatSpec with Matchers:

  it should "select the command runner key-hints footer state" in {
    val enabled = CommandRunnerOptionSelections.default(AppConfig.default)
    enabled("command-runner-key-hints") shouldBe 0

    val disabled = CommandRunnerOptionSelections.default(AppConfig.default.withCommandRunnerShowKeyHints(false))
    disabled("command-runner-key-hints") shouldBe 1
  }

  it should "select the drop caps enabled state" in {
    val enabled = CommandRunnerOptionSelections.default(AppConfig.default)
    enabled("drop-caps-enabled") shouldBe 0

    val disabled = CommandRunnerOptionSelections.default(AppConfig.default.withDropCapsEnabled(false))
    disabled("drop-caps-enabled") shouldBe 1
  }

  it should "select live Markdown in the terminal off by default" in {
    CommandRunnerOptionSelections.default(AppConfig.default)("markdown-live-in-terminal") shouldBe 1

    val enabled = CommandRunnerOptionSelections.default(AppConfig.default.withMarkdownLiveInTerminal(true))
    enabled("markdown-live-in-terminal") shouldBe 0
  }

  "CommandRunnerOptionSelections" should "derive option indices from current app config" in {
    val codeFont = FontLoader.FontFamilyCatalog.system.monospace.drop(1).headOption.getOrElse("missing-code-font")
    val textFont = FontLoader.FontFamilyCatalog.system.text.drop(1).headOption.getOrElse("missing-text-font")
    val uiFont   = FontLoader.FontFamilyCatalog.system.ui.drop(1).headOption.getOrElse("missing-ui-font")
    val config = AppConfig.default.copy(
      surfaceConfig = AppConfig.default.surfaceConfig.copy(
        contextualToolbarDisplayMode = ToolbarDisplayMode.TextOnly,
        showLineNumbers = false,
        wordWrapEnabled = false,
        contextualToolbarEnabled = false
      ),
      cursorConfig = CursorConfig(mode = CursorMode.Blink),
      statusLine = StatusLineConfig(List(StatusSegment.Position, StatusSegment.Title), StatusLinePlacement.Pinned),
      documentConfig = DocumentConfig(
        markdownViewMode = MarkdownViewMode.LivePreview,
        defaultMode = DefaultDocumentMode.RichText
      ),
      interfaceConfig = InterfaceConfig(density = InterfaceDensity.Compact, menuBar = MenuBarMode.Alt),
      windowConfig = WindowConfig(chromeMode = WindowChromeMode.NativeThemed),
      languageToolsConfig = LanguageToolsConfig(spellCheck = SpellCheckConfig(enabled = true)),
      editorConfig = EditorConfig(
        fontConfig = AppConfig.default.editorConfig.fontConfig.copy(
          codeFontFamily = codeFont,
          textFontFamily = textFont,
          uiFontFamily = uiFont,
          textScaleMode = TextScaleMode.Manual,
          enableLigatures = false,
          textLigatures = false,
          uiLigatures = true
        )
      )
    )

    val selections = CommandRunnerOptionSelections.default(config)

    selections("cursor-mode") shouldBe 0
    selections("status-title") shouldBe 0
    selections("status-position") shouldBe 0
    selections("status-word-count") shouldBe 1
    selections("status-char-count") shouldBe 1
    selections("status-reading-time") shouldBe 1
    selections("status-placement") shouldBe 0
    selections("interface-density") shouldBe 0
    selections("window-chrome") shouldBe 2
    selections("menu-bar") shouldBe 1
    selections("markdown-view") shouldBe 2
    selections("default-document-mode") shouldBe 2
    selections("drop-caps-enabled") shouldBe 0
    selections("contextual-toolbar-display") shouldBe 1
    // issue #1044: "spellcheck-enabled" now encodes On=0/Off=1 (`enabledIndex`) like every other boolean toggle,
    // for a config with spellCheck.enabled = true -- previously the dedicated On=1/Off=0 `spellCheckEnabledIndex`.
    selections("spellcheck-enabled") shouldBe 0
    selections("line-numbers") shouldBe 1
    selections("status-placement") shouldBe 0
    selections("status-position") shouldBe 0
    selections("status-language") shouldBe 1
    selections("line-wrap") shouldBe 1
    selections("contextual-toolbar") shouldBe 1
    selections("command-runner-key-hints") shouldBe 0
    selections("code-font") shouldBe FontLoader.FontFamilyCatalog.system.monospace.indexOf(codeFont)
    selections("text-font") shouldBe FontLoader.FontFamilyCatalog.system.text.indexOf(textFont)
    selections("ui-font") shouldBe FontLoader.FontFamilyCatalog.system.ui.indexOf(uiFont)
    selections("text-scale-mode") shouldBe 1
    selections("code-ligatures") shouldBe 1
    selections("text-ligatures") shouldBe 1
    selections("ui-ligatures") shouldBe 0
  }

  it should "fall back to the first font option when a configured family is unavailable" in {
    val config = AppConfig.default.withFontConfig(
      AppConfig.default.editorConfig.fontConfig.copy(
        codeFontFamily = "Unavailable Code",
        textFontFamily = "Unavailable Text",
        uiFontFamily = "Unavailable UI"
      )
    )

    val selections = CommandRunnerOptionSelections.default(config)

    selections("code-font") shouldBe 0
    selections("text-font") shouldBe 0
    selections("ui-font") shouldBe 0
  }

  it should "select the configured render fps target and repaint granularity" in {
    val selections = CommandRunnerOptionSelections.default(
      AppConfig.default
        .withRenderFpsTarget(RenderFpsTarget.Uncapped)
        .withRenderDamageGranularity(RenderDamageGranularity.Cells)
    )

    selections("render-fps") shouldBe 4
    selections("render-damage-granularity") shouldBe 1
  }

  it should "select the configured renderer" in {
    CommandRunnerOptionSelections.default(AppConfig.default)("render-backend") shouldBe 0
    CommandRunnerOptionSelections.default(AppConfig.default.withRenderBackend(RenderBackendSetting.Skia))(
      "render-backend"
    ) shouldBe 1
    CommandRunnerOptionSelections.default(AppConfig.default.withRenderBackend(RenderBackendSetting.SkiaRaster))(
      "render-backend"
    ) shouldBe 2
    CommandRunnerOptionSelections.default(AppConfig.default)("render-wayland") shouldBe 0
    CommandRunnerOptionSelections.default(AppConfig.default.withRenderWayland(WaylandRender.XWayland))(
      "render-wayland"
    ) shouldBe 1
  }

  it should "reflect whether the word goal, line ending and indentation status segments are shown" in {
    val shown = AppConfig.default.withStatusLineSegments(
      List(StatusSegment.WordGoal, StatusSegment.LineEnding, StatusSegment.Indentation)
    )
    val hidden = AppConfig.default.withStatusLineSegments(Nil)

    CommandRunnerOptionSelections.default(shown)("status-word-goal") shouldBe 0
    CommandRunnerOptionSelections.default(shown)("status-line-ending") shouldBe 0
    CommandRunnerOptionSelections.default(shown)("status-indentation") shouldBe 0
    CommandRunnerOptionSelections.default(hidden)("status-word-goal") shouldBe 1
    CommandRunnerOptionSelections.default(hidden)("status-line-ending") shouldBe 1
    CommandRunnerOptionSelections.default(hidden)("status-indentation") shouldBe 1
  }
