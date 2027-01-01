package com.serenity.command

import com.serenity.config.*

/** Editor text-display settings items (line numbers, gutter, wrap, contextual toolbar). Split out of
  * `CommandRunnerSettingsItems` to keep both under the architecture size targets -- see that object's doc.
  */
private[command] object CommandRunnerSettingsTextDisplayItems:

  private[command] def lineNumbersOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "line-numbers",
      label = "Line Numbers",
      selectedIndex = optionSelections.getOrElse("line-numbers", 0),
      enabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetLineNumbers(true))),
      disabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetLineNumbers(false))),
      hint = "Show or hide line numbers"
    )

  private[command] def lineNumberSideOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandSurfaceItem.OptionItem(
      id = "line-number-side",
      label = "Line Number Side",
      options = List(
        CommandOption(
          "Left",
          CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetLineNumberSide(LineNumberSide.Left)))
        ),
        CommandOption(
          "Right",
          CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetLineNumberSide(LineNumberSide.Right)))
        ),
        CommandOption(
          "Both",
          CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetLineNumberSide(LineNumberSide.Both)))
        )
      ),
      selectedIndex = optionSelections.getOrElse("line-number-side", 0),
      category = CommandCategory.Settings,
      hint = Some("Show line numbers on the left, right, or both edges")
    )

  private[command] def lineWrapOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "line-wrap",
      label = "Line Wrap",
      selectedIndex = optionSelections.getOrElse("line-wrap", 0),
      enabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetWordWrap(true))),
      disabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetWordWrap(false))),
      hint = "Wrap long logical lines to the editor width"
    )

  private[command] def insertSpacesOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "insert-spaces",
      label = "Insert Spaces",
      selectedIndex = optionSelections.getOrElse("insert-spaces", 0),
      enabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetInsertSpaces(true))),
      disabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetInsertSpaces(false))),
      hint = "On: Tab inserts spaces. Off: Tab inserts a tab character"
    )

  private[command] def visualLineNavigationOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "visual-line-navigation",
      label = "Visual Line Navigation",
      selectedIndex = optionSelections.getOrElse("visual-line-navigation", 0),
      enabledIntent =
        CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetVisualLineCursorNavigation(true))),
      disabledIntent =
        CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetVisualLineCursorNavigation(false))),
      hint = "Move Up/Down by wrapped visual row instead of logical line"
    )

  private[command] def typewriterScrollingOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "typewriter-scrolling",
      label = "Typewriter Scrolling",
      selectedIndex = optionSelections.getOrElse("typewriter-scrolling", 1),
      enabledIntent =
        CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetTypewriterScrolling(true))),
      disabledIntent =
        CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetTypewriterScrolling(false))),
      hint = "Keep the cursor's line vertically centred as you type, padding past the document's end"
    )

  private[command] def focusedTextBodyOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "focused-text-body",
      label = "Text Body Focus",
      selectedIndex = optionSelections.getOrElse("focused-text-body", 1),
      enabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetFocusedTextBody(true))),
      disabledIntent = CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetFocusedTextBody(false))),
      hint = "Dim text outside the active body"
    )

  private[command] def contextualToolbarOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "contextual-toolbar",
      label = "Contextual Toolbar",
      selectedIndex = optionSelections.getOrElse("contextual-toolbar", 0),
      enabledIntent =
        CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetContextualToolbarEnabled(true))),
      disabledIntent =
        CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetContextualToolbarEnabled(false))),
      hint = "Show the floating rich-text toolbar near the cursor"
    )

  private[command] def contextualToolbarDisplayModeOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandSurfaceItem.OptionItem(
      id = "contextual-toolbar-display",
      label = "Contextual Toolbar Style",
      options = List(
        CommandOption(
          "Icon Only",
          CommandIntent.Settings(
            SettingsIntent.TextDisplay(TextDisplayIntent.SetContextualToolbarDisplayMode(ToolbarDisplayMode.IconOnly))
          )
        ),
        CommandOption(
          "Text Only",
          CommandIntent.Settings(
            SettingsIntent.TextDisplay(TextDisplayIntent.SetContextualToolbarDisplayMode(ToolbarDisplayMode.TextOnly))
          )
        ),
        CommandOption(
          "Icon + Text",
          CommandIntent.Settings(
            SettingsIntent.TextDisplay(
              TextDisplayIntent.SetContextualToolbarDisplayMode(ToolbarDisplayMode.IconAndText)
            )
          )
        )
      ),
      selectedIndex = optionSelections.getOrElse("contextual-toolbar-display", 2),
      category = CommandCategory.Settings,
      hint = Some("Toolbar labels as icons, text, or both")
    )

  private[command] def commandRunnerKeyHintsOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "command-runner-key-hints",
      label = "Command Runner Key Hints",
      selectedIndex = optionSelections.getOrElse("command-runner-key-hints", 0),
      enabledIntent = CommandIntent.Settings(
        SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetCommandRunnerShowKeyHints(true))
      ),
      disabledIntent = CommandIntent.Settings(
        SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetCommandRunnerShowKeyHints(false))
      ),
      hint = "Persistent key-binding footer in the palette and settings surface"
    )

  private[command] def settingsGroupPreviewsOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "settings-group-previews",
      label = "Settings Group Previews",
      selectedIndex = optionSelections.getOrElse("settings-group-previews", 1),
      enabledIntent =
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetSettingsGroupPreviews(true))),
      disabledIntent =
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetSettingsGroupPreviews(false))),
      hint = "Preview a selected settings group's contents beneath it, dimmed"
    )

  private[command] def paletteResultCountOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "palette-result-count",
      label = "Palette Result Count",
      selectedIndex = optionSelections.getOrElse("palette-result-count", 0),
      enabledIntent =
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteResultCount(true))),
      disabledIntent =
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteResultCount(false))),
      hint = "Count the palette's results at the end of its query while you type"
    )

  private[command] def paletteUnderlineMatchesOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "palette-underline-matches",
      label = "Palette Match Underline",
      selectedIndex = optionSelections.getOrElse("palette-underline-matches", 0),
      enabledIntent =
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteUnderlineMatches(true))),
      disabledIntent =
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteUnderlineMatches(false))),
      hint = "Underline the letters of each palette result that your query matched"
    )

  private[command] def paletteSectionHeadingsOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers.enabledOptionItem(
      id = "palette-section-headings",
      label = "Palette Section Headings",
      selectedIndex = optionSelections.getOrElse("palette-section-headings", 0),
      enabledIntent =
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteSectionHeadings(true))),
      disabledIntent =
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteSectionHeadings(false))),
      hint = "Group the palette's results under a heading for each section"
    )

  private[command] def paletteInlineCompletionOptionItem(
    optionSelections: Map[String, Int]
  ): CommandSurfaceItem.OptionItem =
    CommandRunnerSettingsOptionItemHelpers
      .enabledOptionItem(
        id = "palette-inline-completion",
        label = "Palette Inline Completion",
        selectedIndex = optionSelections.getOrElse("palette-inline-completion", 0),
        enabledIntent = CommandIntent.Settings(
          SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteInlineCompletion(true))
        ),
        disabledIntent = CommandIntent.Settings(
          SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteInlineCompletion(false))
        ),
        hint = "Offer to finish the query as the highlighted result, Tab taking it"
      )
      .copy(disabledReason =
        Option.when(optionSelections.get("palette-style").contains(PaletteStyle.values.indexOf(PaletteStyle.Bar)))(
          "The bar style always completes inline"
        )
      )

  private[command] def paletteStyleOptionItem(optionSelections: Map[String, Int]): CommandSurfaceItem.OptionItem =
    def option(label: String, style: PaletteStyle) =
      CommandOption(
        label,
        CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteStyle(style)))
      )
    CommandSurfaceItem.OptionItem(
      id = "palette-style",
      label = "Palette Style",
      options = List(option("List", PaletteStyle.List), option("Bar", PaletteStyle.Bar)),
      selectedIndex = optionSelections.getOrElse("palette-style", 0),
      category = CommandCategory.Settings,
      hint = Some("List the palette's results under its query, or show the query alone, completing what Enter runs")
    )
