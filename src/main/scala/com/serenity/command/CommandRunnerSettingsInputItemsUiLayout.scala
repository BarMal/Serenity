package com.serenity.command

import com.serenity.config.*
import com.serenity.state.models.IndentationSettings

/** UI spacing and command-runner layout input items. Split out of `CommandRunnerSettingsInputItems.build` to keep both
  * under the architecture size targets -- see that object's doc.
  */
private[command] object CommandRunnerSettingsInputItemsUiLayout:

  private[command] def uiSpacingItems(
    elementGapValue: String,
    outlineThicknessValue: String,
    cornerRadiusValue: String,
    tabMaxWidthValue: String
  ): List[CommandSurfaceItem.InputItem] = List(
    CommandSurfaceItem.InputItem(
      id = "ui-element-gap",
      label = "UI Element Gap",
      hint = s"Cells, decimals supported (${AppConfig.MinUiElementGap}-${AppConfig.MaxUiElementGap})",
      currentValue = elementGapValue,
      kind = CommandSurfaceItem.InputKind.Numeric(decimal = true),
      parse = text =>
        text.toDoubleOption
          .filter(value => value >= AppConfig.MinUiElementGap && value <= AppConfig.MaxUiElementGap)
          .map(commandIntentArg =>
            CommandIntent
              .Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetUiElementGap(commandIntentArg)))
          ),
      category = CommandCategory.Settings,
      // "auto" here is correct as-is: this is the *default* value (what resetting would produce), which really is
      // "unset, surface-resolved" by design -- unlike `currentValue` above, which now shows the surface-specific
      // number (see `derivedValues.elementGapValue`).
      defaultValue =
        Some(AppConfig.default.interfaceConfig.elementGap.fold("auto")(CommandRunnerSettingsInputItems.formatDecimal))
    ),
    CommandSurfaceItem.InputItem(
      id = "ui-outline-thickness",
      label = "UI Outline Thickness",
      hint = s"Pixels (${AppConfig.MinUiOutlineThicknessPx}-${AppConfig.MaxUiOutlineThicknessPx})",
      currentValue = outlineThicknessValue,
      kind = CommandSurfaceItem.InputKind.Numeric(decimal = false),
      parse = text =>
        text.toIntOption
          .filter(value => value >= AppConfig.MinUiOutlineThicknessPx && value <= AppConfig.MaxUiOutlineThicknessPx)
          .map(commandIntentArg =>
            CommandIntent
              .Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetUiOutlineThicknessPx(commandIntentArg)))
          ),
      category = CommandCategory.Settings,
      defaultValue = Some(AppConfig.default.interfaceConfig.outlineThicknessPx.toString)
    ),
    CommandSurfaceItem.InputItem(
      id = "ui-corner-radius",
      label = "UI Corner Radius",
      hint = s"Pixels, 0 is square (${AppConfig.MinUiCornerRadiusPx}-${AppConfig.MaxUiCornerRadiusPx})",
      currentValue = cornerRadiusValue,
      kind = CommandSurfaceItem.InputKind.Numeric(decimal = false),
      parse = text =>
        text.toIntOption
          .filter(value => value >= AppConfig.MinUiCornerRadiusPx && value <= AppConfig.MaxUiCornerRadiusPx)
          .map(commandIntentArg =>
            CommandIntent
              .Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetUiCornerRadiusPx(commandIntentArg)))
          ),
      category = CommandCategory.Settings,
      defaultValue = Some(AppConfig.default.interfaceConfig.cornerRadiusPx.toString)
    ),
    CommandSurfaceItem.InputItem(
      id = "tab-max-width",
      label = "Tab Max Width",
      hint = s"Cells, the widest a tab may be (${TabMaxWidth.Min}-${TabMaxWidth.Max})",
      currentValue = tabMaxWidthValue,
      kind = CommandSurfaceItem.InputKind.Numeric(decimal = false),
      parse = text =>
        text.toIntOption
          .filter(value => value >= TabMaxWidth.Min && value <= TabMaxWidth.Max)
          .map(commandIntentArg =>
            CommandIntent
              .Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetTabMaxWidth(commandIntentArg)))
          ),
      category = CommandCategory.Settings,
      defaultValue = Some(TabMaxWidth.Default.toString)
    )
  )

  private[command] def paletteItems(recentCount: Int): List[CommandSurfaceItem.InputItem] = List(
    CommandSurfaceItem.InputItem(
      id = "palette-recent-count",
      label = "Palette Recent Commands",
      hint = s"How many recently run commands an empty palette lists first " +
        s"(${SurfaceConfig.MinPaletteRecentCount}-${SurfaceConfig.MaxPaletteRecentCount}, 0 for none)",
      currentValue = recentCount.toString,
      kind = CommandSurfaceItem.InputKind.Numeric(decimal = false),
      parse = text =>
        text.trim.toIntOption
          .filter(count => count >= SurfaceConfig.MinPaletteRecentCount && count <= SurfaceConfig.MaxPaletteRecentCount)
          .map(count =>
            CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteRecentCount(count)))
          ),
      category = CommandCategory.Settings,
      defaultValue = Some(SurfaceConfig.DefaultPaletteRecentCount.toString)
    )
  )

  private[command] def indentationItems(tabSize: Int): List[CommandSurfaceItem.InputItem] = List(
    CommandSurfaceItem.InputItem(
      id = "tab-size",
      label = "Tab Size",
      hint =
        s"Columns per tab stop and per indent (${IndentationSettings.MinTabSize}-${IndentationSettings.MaxTabSize})",
      currentValue = tabSize.toString,
      kind = CommandSurfaceItem.InputKind.Numeric(decimal = false),
      parse = text =>
        text.trim.toIntOption
          .filter(size => size >= IndentationSettings.MinTabSize && size <= IndentationSettings.MaxTabSize)
          .map(size => CommandIntent.Settings(SettingsIntent.TextDisplay(TextDisplayIntent.SetTabSize(size)))),
      category = CommandCategory.Settings,
      defaultValue = Some(IndentationSettings.DefaultTabSize.toString)
    )
  )

  private[command] def lineNumberSpacingItems(
    marginLeftValue: String,
    marginRightValue: String,
    paddingValue: String
  ): List[CommandSurfaceItem.InputItem] =
    def cellsItem(
      id: String,
      label: String,
      hint: String,
      currentValue: String,
      // A string, not an `Int`: `default` here is the *default* value hint ("auto", unset/surface-resolved by
      // design) -- see the matching note on `uiSpacingItems`'s `defaultValue`. `currentValue` is a separate string
      // for the same reason: `marginLeft`/`padding` now show the surface-specific number (`derivedValues`), while
      // `marginRight` (still a plain `Int`, no surface-aware default) is just `.toString`-ed by the caller.
      default: String,
      intent: Int => TextDisplayIntent
    ): CommandSurfaceItem.InputItem =
      CommandSurfaceItem.InputItem(
        id = id,
        label = label,
        hint = hint,
        currentValue = currentValue,
        kind = CommandSurfaceItem.InputKind.Numeric(decimal = false),
        parse = text =>
          text.toIntOption
            .filter(value => value >= 0 && value <= LineNumberLayout.MaxCells)
            .map(cells => CommandIntent.Settings(SettingsIntent.TextDisplay(intent(cells)))),
        category = CommandCategory.Settings,
        defaultValue = Some(default)
      )

    val defaults = LineNumberLayout()
    List(
      cellsItem(
        "line-number-margin-left",
        "Line Number Margin (Left)",
        s"Cells from the left edge to the counter (0-${LineNumberLayout.MaxCells})",
        marginLeftValue,
        defaults.marginLeft.fold("auto")(_.toString),
        TextDisplayIntent.SetLineNumberMarginLeft(_)
      ),
      cellsItem(
        "line-number-margin-right",
        "Line Number Margin (Right)",
        s"Cells from the right edge to the counter (0-${LineNumberLayout.MaxCells})",
        marginRightValue,
        defaults.marginRight.toString,
        TextDisplayIntent.SetLineNumberMarginRight(_)
      ),
      cellsItem(
        "line-number-padding",
        "Line Number Padding",
        s"Cells between the counter and the content (0-${LineNumberLayout.MaxCells})",
        paddingValue,
        defaults.padding.fold("auto")(_.toString),
        TextDisplayIntent.SetLineNumberPadding(_)
      )
    )
