package com.serenity.command

import com.serenity.config.*
import com.serenity.lsp.config.LanguageId
import com.serenity.ui.fonts.FontLoader.TextScaleMode
import com.serenity.ui.presets.UiPreset

/** Builds command-runner settings option rows and static settings command rows.
  *
  * Cursor, appearance, panel, and text-display settings items live in sibling `CommandRunnerSettings*Items` objects in
  * this package -- split out to keep every file under the architecture size targets.
  * [[CommandRunnerSettingsOptionItemHelpers]] holds `boundedOptionIndex`/`enabledOptionItem`, shared by this object and
  * those siblings alike.
  */
object CommandRunnerSettingsItems:

  /** The built-in and saved-custom preset options shared by every preset picker (`ui-preset-select`, and the issue
    * #1060 conversion of Apply/Overwrite/Delete/Reset from typed names onto the same carousel), keyed by `presetIntent`
    * so each picker's options carry its own `UiPresetsIntent`.
    */
  private def presetCommandOptions(
    previews: List[UiPreset.Preview],
    presetIntent: String => UiPresetsIntent
  ): (List[CommandOption], List[CommandOption]) =
    val builtInOptions = UiPreset.builtIns.map { preset =>
      val preview = UiPreset.Preview.fromPreset(preset)
      CommandOption(preview.name, CommandIntent.UiPresets(presetIntent(preview.name)), hint = Some(preview.hint))
    }
    val customOptions = normalizedUiPresetPreviews(previews).map { preview =>
      CommandOption(preview.name, CommandIntent.UiPresets(presetIntent(preview.name)), hint = Some(preview.hint))
    }
    (builtInOptions, customOptions)

  private[command] def uiPresetSelectOptionItem(
    previews: List[UiPreset.Preview],
    optionSelections: Map[String, Int] = Map.empty
  ): CommandSurfaceItem.OptionItem =
    val (builtInOptions, customOptions) = presetCommandOptions(previews, UiPresetsIntent.ApplyUiPreset(_))
    val options                         = builtInOptions ++ customOptions
    val selectedIndex =
      optionSelections
        .get("ui-preset-custom")
        .filter(_ => customOptions.nonEmpty)
        .map(index =>
          builtInOptions.size + CommandRunnerSettingsOptionItemHelpers.boundedOptionIndex(index, customOptions)
        )
        .getOrElse(
          CommandRunnerSettingsOptionItemHelpers
            .boundedOptionIndex(optionSelections.getOrElse("ui-preset-built-in", 0), builtInOptions)
        )

    CommandSurfaceItem.OptionItem(
      id = "ui-preset-select",
      label = "Select Preset",
      options = options,
      selectedIndex = CommandRunnerSettingsOptionItemHelpers.boundedOptionIndex(selectedIndex, options),
      category = CommandCategory.Settings,
      hint = Some("Built-in and saved presets")
    )

  /** issue #1060: Apply/Overwrite/Delete/Reset used to require typing the target preset's exact name; they now pick
    * from the same built-in-plus-saved catalog `ui-preset-select` already carousels through. Invalid combinations
    * (overwriting or deleting a built-in, say) are unchanged -- `StateManagerUiPresetEffects` already rejects those
    * with a status message rather than this picker needing to filter them out.
    */
  private[command] def presetActionOptionItem(
    id: String,
    label: String,
    hint: String,
    previews: List[UiPreset.Preview],
    editingPresetName: Option[String],
    presetIntent: String => UiPresetsIntent
  ): CommandSurfaceItem.OptionItem =
    val (builtInOptions, customOptions) = presetCommandOptions(previews, presetIntent)
    val options                         = builtInOptions ++ customOptions
    val selectedIndex = editingPresetName
      .map(name => options.indexWhere(_.label == name))
      .filter(_ >= 0)
      .getOrElse(0)

    CommandSurfaceItem.OptionItem(
      id = id,
      label = label,
      options = options,
      selectedIndex = CommandRunnerSettingsOptionItemHelpers.boundedOptionIndex(selectedIndex, options),
      category = CommandCategory.Settings,
      hint = Some(hint)
    )

  private[command] def markdownViewOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandSurfaceItem.OptionItem(
      id = "markdown-view",
      label = "Markdown View",
      options = List(
        CommandOption("Source", CommandIntent.View(ViewIntent.SetMarkdownViewMode(MarkdownViewMode.Source))),
        CommandOption(
          "Split Preview",
          CommandIntent.View(ViewIntent.SetMarkdownViewMode(MarkdownViewMode.SplitPreview))
        ),
        CommandOption(
          "Live Preview",
          CommandIntent.View(ViewIntent.SetMarkdownViewMode(MarkdownViewMode.LivePreview))
        ),
        CommandOption("Read", CommandIntent.View(ViewIntent.SetMarkdownViewMode(MarkdownViewMode.Read)))
      ),
      selectedIndex = optionSelections.getOrElse("markdown-view", 0),
      category = CommandCategory.Settings,
      hint = Some("Source, side preview, live preview, or read mode")
    )

  private[command] def defaultDocumentModeOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandSurfaceItem.OptionItem(
      id = "default-document-mode",
      label = "Default Document",
      options = List(
        CommandOption(
          "Plain Text",
          CommandIntent.View(ViewIntent.SetDefaultDocumentMode(DefaultDocumentMode.PlainText))
        ),
        CommandOption("Markdown", CommandIntent.View(ViewIntent.SetDefaultDocumentMode(DefaultDocumentMode.Markdown))),
        CommandOption("Rich Text", CommandIntent.View(ViewIntent.SetDefaultDocumentMode(DefaultDocumentMode.RichText)))
      ),
      selectedIndex = optionSelections.getOrElse("default-document-mode", 0),
      category = CommandCategory.Settings,
      hint = Some("Mode for newly-created documents")
    )

  private[command] def markdownLiveInTerminalOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "markdown-live-in-terminal",
      label = "Live Markdown in the Terminal",
      selectedIndex = optionSelections.getOrElse("markdown-live-in-terminal", 1),
      enabledIntent = CommandIntent.View(ViewIntent.SetMarkdownLiveInTerminal(true)),
      disabledIntent = CommandIntent.View(ViewIntent.SetMarkdownLiveInTerminal(false)),
      hint = "Hide Markdown markers off the caret's line in live preview in the terminal"
    )

  private[command] def dropCapsEnabledOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "drop-caps-enabled",
      label = "Drop Caps",
      selectedIndex = optionSelections.getOrElse("drop-caps-enabled", 0),
      enabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetDropCapsEnabled(true))),
      disabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetDropCapsEnabled(false))),
      hint = "Render a flagged paragraph's first letter as a large multi-line glyph"
    )

  private[command] def followSystemOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "follow-system-theme",
      label = "Follow OS Appearance",
      selectedIndex = optionSelections.getOrElse("follow-system-theme", 1),
      enabledIntent = CommandIntent.Theme(ThemeIntent.SetFollowSystem(true)),
      disabledIntent = CommandIntent.Theme(ThemeIntent.SetFollowSystem(false)),
      hint = "Switch theme with the OS light, dark or high-contrast setting; picking a theme turns it off"
    )

  private[command] def launchBehaviourOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    def option(label: String, behaviour: LaunchBehaviour): CommandOption =
      CommandOption(
        label,
        CommandIntent.Settings(SettingsIntent.General(GeneralSettingsIntent.SetLaunchBehaviour(behaviour)))
      )
    CommandSurfaceItem.OptionItem(
      id = "on-launch",
      label = "On Launch",
      options =
        List(option("Start Page", LaunchBehaviour.StartPage), option("Last Session", LaunchBehaviour.LastSession)),
      selectedIndex = optionSelections.getOrElse("on-launch", 0),
      category = CommandCategory.Settings,
      hint = Some("What Serenity shows on startup when no document is given")
    )

  private[command] def autoSaveModeOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    def option(label: String, mode: AutoSaveMode): CommandOption =
      CommandOption(
        label,
        CommandIntent.Settings(SettingsIntent.General(GeneralSettingsIntent.SetAutoSaveMode(mode)))
      )
    CommandSurfaceItem.OptionItem(
      id = "auto-save-mode",
      label = "Auto Save",
      options = List(
        option("Off", AutoSaveMode.Off),
        option("After Delay", AutoSaveMode.AfterDelay),
        option("On Focus Change", AutoSaveMode.OnFocusChange),
        option("On Window Change", AutoSaveMode.OnWindowChange)
      ),
      selectedIndex = optionSelections.getOrElse("auto-save-mode", 0),
      category = CommandCategory.Settings,
      hint = Some("Write a file's unsaved changes after a pause, or when you leave the buffer or window")
    )

  private[command] def appModeOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandSurfaceItem.OptionItem(
      id = "app-mode",
      label = "App Mode",
      options = List(
        CommandOption("Code", CommandIntent.View(ViewIntent.SetAppMode(AppMode.Code))),
        CommandOption("Prose", CommandIntent.View(ViewIntent.SetAppMode(AppMode.Prose)))
      ),
      selectedIndex = optionSelections.getOrElse("app-mode", 0),
      category = CommandCategory.Settings,
      hint = Some("Code or prose workspace -- filters which settings are shown below")
    )

  // issue #1044: was ordered Off/On, one of three toggles in the settings tree still encoding "On" as index 1
  // instead of the `enabledOptionItem` convention (index 0) every other boolean toggle follows -- normalized to
  // that helper, matching `CommandRunnerOptionSelections.default`'s corresponding `enabledIndex` computation.
  private[command] def showAllSettingsOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "settings-show-all",
      label = "Show All Settings",
      selectedIndex = optionSelections.getOrElse("settings-show-all", 1),
      enabledIntent = CommandIntent.View(ViewIntent.SetShowAllSettingsRegardlessOfMode(true)),
      disabledIntent = CommandIntent.View(ViewIntent.SetShowAllSettingsRegardlessOfMode(false)),
      hint = "Show settings hidden by the app mode above, or with no effect in this frontend"
    )

  // issue #1044: same normalization as `showAllSettingsOptionItem` above -- was ordered Off/On.
  private[command] def spellCheckOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "spellcheck-enabled",
      label = "Spell Check",
      selectedIndex = optionSelections.getOrElse("spellcheck-enabled", 1),
      enabledIntent = CommandIntent.Settings(SettingsIntent.SpellCheck(SpellCheckIntent.SetSpellCheckEnabled(true))),
      disabledIntent = CommandIntent.Settings(SettingsIntent.SpellCheck(SpellCheckIntent.SetSpellCheckEnabled(false))),
      hint = "Check prose buffers"
    )

  private[command] def normalizedUiPresetNames(names: List[String]): List[String] =
    names
      .map(_.trim)
      .filter(_.nonEmpty)
      .distinctBy(_.toLowerCase)
      .sortBy(_.toLowerCase)

  private[command] def normalizedUiPresetPreviews(previews: List[UiPreset.Preview]): List[UiPreset.Preview] =
    previews
      .map(preview => preview.copy(name = preview.name.trim, hint = preview.hint.trim))
      .filter(_.name.nonEmpty)
      .distinctBy(_.name.toLowerCase)
      .sortBy(_.name.toLowerCase)

  private[command] def codeFontGroupItem(
    optionSelections: Map[String, Int],
    availableFamilies: List[String]
  ): CommandSurfaceItem.GroupItem =
    fontFamilyGroupItem(
      id = "code-font",
      label = "Code Font",
      selectedIndex = optionSelections.getOrElse("code-font", 0),
      families = availableFamilies,
      intent =
        commandIntentArg => CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetCodeFontFamily(commandIntentArg))),
      hint = "Used in code buffers"
    )

  private[command] def textFontGroupItem(
    optionSelections: Map[String, Int],
    availableFamilies: List[String]
  ): CommandSurfaceItem.GroupItem =
    fontFamilyGroupItem(
      id = "text-font",
      label = "Text Font",
      selectedIndex = optionSelections.getOrElse("text-font", 0),
      families = availableFamilies,
      intent =
        commandIntentArg => CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextFontFamily(commandIntentArg))),
      hint = "Used in prose buffers"
    )

  /** issue #1060: rich-text selection font family used to be typed free text, the only font family in the settings tree
    * that wasn't a picker; unlike `codeFontGroupItem`/`textFontGroupItem`/`uiFontGroupItem` it has no persisted
    * `AppConfig` value of its own to read a current selection back from (it formats whatever text is selected, not a
    * standing document default), so -- exactly as the free-text version's always-blank `currentValue` did -- there is
    * no meaningful "current" family to preselect; it opens on the first available family.
    */
  private[command] def richTextFontGroupItem(
    optionSelections: Map[String, Int],
    availableFamilies: List[String]
  ): CommandSurfaceItem.GroupItem =
    fontFamilyGroupItem(
      id = "rich-text-font-family",
      label = "Selection Font Family",
      selectedIndex = optionSelections.getOrElse("rich-text-font-family", 0),
      families = availableFamilies,
      intent = commandIntentArg => CommandIntent.RichText(RichTextIntent.SetRichTextFontFamily(commandIntentArg)),
      hint = "Applied to the current selection"
    )

  private[command] def uiFontGroupItem(
    optionSelections: Map[String, Int],
    availableFamilies: List[String]
  ): CommandSurfaceItem.GroupItem =
    fontFamilyGroupItem(
      id = "ui-font",
      label = "UI Font",
      selectedIndex = optionSelections.getOrElse("ui-font", 0),
      families = availableFamilies,
      intent =
        commandIntentArg => CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetUiFontFamily(commandIntentArg))),
      hint = "Used in the app interface"
    )

  private[command] def textScaleModeOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    val options = List(
      CommandOption(
        "Auto",
        CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextScaleMode(TextScaleMode.Auto))),
        Some("Use display transform")
      ),
      CommandOption(
        "Manual",
        CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextScaleMode(TextScaleMode.Manual))),
        Some("Use configured multiplier")
      ),
      CommandOption(
        "Off",
        CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextScaleMode(TextScaleMode.Off))),
        Some("Use unscaled point sizes")
      )
    )
    CommandSurfaceItem.OptionItem(
      id = "text-scale-mode",
      label = "Text Scale Mode",
      options = options,
      selectedIndex = CommandRunnerSettingsOptionItemHelpers
        .boundedOptionIndex(optionSelections.getOrElse("text-scale-mode", 0), options),
      category = CommandCategory.Settings,
      hint = Some("How font sizes adapt to the display")
    )

  private[command] def textFontOptionItem(
    optionSelections: Map[String, Int],
    availableFamilies: List[String]
  ): CommandSurfaceItem.OptionItem =
    fontFamilyOptionItem(
      id = "text-font",
      label = "Text Font",
      optionSelections = optionSelections,
      families = availableFamilies,
      intent =
        commandIntentArg => CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextFontFamily(commandIntentArg))),
      hint = "Used in prose buffers"
    )

  private[command] def codeFontOptionItem(
    optionSelections: Map[String, Int],
    availableFamilies: List[String]
  ): CommandSurfaceItem.OptionItem =
    fontFamilyOptionItem(
      id = "code-font",
      label = "Code Font",
      optionSelections = optionSelections,
      families = availableFamilies,
      intent =
        commandIntentArg => CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetCodeFontFamily(commandIntentArg))),
      hint = "Used in code buffers"
    )

  private[command] def uiFontOptionItem(
    optionSelections: Map[String, Int],
    availableFamilies: List[String]
  ): CommandSurfaceItem.OptionItem =
    fontFamilyOptionItem(
      id = "ui-font",
      label = "UI Font",
      optionSelections = optionSelections,
      families = availableFamilies,
      intent =
        commandIntentArg => CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetUiFontFamily(commandIntentArg))),
      hint = "Used in the app interface"
    )

  private def fontFamilyOptionItem(
    id: String,
    label: String,
    optionSelections: Map[String, Int],
    families: List[String],
    intent: String => CommandIntent,
    hint: String
  ): CommandSurfaceItem.OptionItem =
    val options = families.map(family => CommandOption(family, intent(family)))
    CommandSurfaceItem.OptionItem(
      id = id,
      label = label,
      options = options,
      selectedIndex =
        CommandRunnerSettingsOptionItemHelpers.boundedOptionIndex(optionSelections.getOrElse(id, 0), options),
      category = CommandCategory.Settings,
      hint = Some(hint)
    )

  private[command] def fontFamilyGroupItem(
    id: String,
    label: String,
    selectedIndex: Int,
    families: List[String],
    intent: String => CommandIntent,
    hint: String
  ): CommandSurfaceItem.GroupItem =
    val selectedFamily = families.lift(selectedIndex).orElse(families.headOption).getOrElse("")
    val children = families.zipWithIndex.map {
      case (family, index) =>
        CommandSurfaceItem.CommandItem(
          Command.typed(
            s"$id-$index-${family.toLowerCase.replaceAll("[^a-z0-9]+", "-").stripPrefix("-").stripSuffix("-")}",
            hint,
            intent(family),
            CommandCategory.Settings,
            label = family
          )
        )
    }
    CommandSurfaceItem.GroupItem(
      id = id,
      label = label,
      children = children,
      category = CommandCategory.Settings,
      hint = Some(selectedFamily)
    )

  private[command] def codeLigaturesOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandSurfaceItem.OptionItem(
      id = "code-ligatures",
      label = "Code Ligatures",
      options = List(
        CommandOption("On", CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetCodeLigatures(true)))),
        CommandOption("Off", CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetCodeLigatures(false))))
      ),
      selectedIndex = optionSelections.getOrElse("code-ligatures", 0),
      category = CommandCategory.Settings,
      hint = Some("Enable or disable glyph ligatures")
    )

  private[command] def textLigaturesOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandSurfaceItem.OptionItem(
      id = "text-ligatures",
      label = "Prose Ligatures",
      options = List(
        CommandOption("On", CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextLigatures(true)))),
        CommandOption("Off", CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextLigatures(false))))
      ),
      selectedIndex = optionSelections.getOrElse("text-ligatures", 0),
      category = CommandCategory.Settings,
      hint = Some("Enable or disable glyph ligatures")
    )

  private[command] def uiLigaturesOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandSurfaceItem.OptionItem(
      id = "ui-ligatures",
      label = "UI Ligatures",
      options = List(
        CommandOption("On", CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetUiLigatures(true)))),
        CommandOption("Off", CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetUiLigatures(false))))
      ),
      selectedIndex = optionSelections.getOrElse("ui-ligatures", 0),
      category = CommandCategory.Settings,
      hint = Some("Enable or disable glyph ligatures")
    )

  // issue #1057: this built the "Current Buffer Language" settings group's rows. Removed -- buffer-language
  // switchers are one-shot actions with no persisted "current" value shown in their own row, and are now registered
  // directly as `CommandRegistry.languageCommands`, reachable only via the palette.

  /** One picker for the active buffer's language mode (#1047): the rows are the same one-shot switchers that used to be
    * 23 separate palette commands, and the group's hint names what the buffer is right now.
    */
  private[command] def bufferLanguageGroupItem(current: Option[LanguageId]): CommandSurfaceItem.GroupItem =
    def entry(id: String, label: String, language: Option[LanguageId]) =
      CommandSurfaceItem.CommandItem(
        Command.typed(
          id,
          s"Use $label mode for the current buffer.",
          CommandIntent.File(FileIntent.SetBufferLanguage(language)),
          CommandCategory.Settings,
          label = label
        )
      )
    CommandSurfaceItem.GroupItem(
      id = "buffer-language",
      label = "Buffer Language",
      children = entry("lang-plain-text", "Plain Text", None) ::
        LanguageId.values.toList
          .sortBy(_.displayName)
          .map(lang => entry(s"lang-${lang.id}", lang.displayName, Some(lang))),
      category = CommandCategory.Settings,
      hint = Some(current.fold("Plain Text")(_.displayName))
    )

  /** The theme picker, listing every theme the theme manager found on disk with the current one as the hint. */
  private[command] def themeGroupItem(themeNames: List[String], current: Option[String]): CommandSurfaceItem.GroupItem =
    CommandSurfaceItem.GroupItem(
      id = "theme",
      label = "Theme",
      children = themeNames.map(name => CommandSurfaceItem.CommandItem(ThemeCommands.applyTheme(name))),
      category = CommandCategory.Settings,
      hint = current.orElse(Some("Pick a theme"))
    )
