package com.serenity.config

/** Cursor, interface density and window chrome. */
private[config] object ConfigFieldsCursorAndWindow:

  import AppConfigOps.*
  import ConfigFieldSyntax.*
  import FieldCodec.*

  private def panelEscapeTarget(mode: AppMode): ConfigField[PanelEscapeTarget] =
    field(s"ui.panel.escape_returns_to.${mode.configKey}")(
      enumerated(PanelEscapeTarget.values, PanelEscapeTarget.fromConfigKey, _.configKey)
    )(_.inputConfig.panelEscapeReturnsTo.forMode(mode), (config, value) => config.withPanelEscapeTarget(mode, value))

  val fields: List[ConfigField[?]] = List(
    // -- Cursor ----------------------------------------------------------------------------------------------------------
    named("editor.cursor.mode", "cursorMode", "cursor.mode", "cursor_mode")(
      enumerated(CursorMode.values, CursorMode.fromConfigKey, _.configKey)
    )(
      _.cursorMode,
      (config, value) => config.withCursorMode(value)
    ),
    named("editor.cursor.active_color", "cursorActiveColor", "cursor.active.color", "cursor_active_color")(
      color.orEmpty
    )(
      _.cursorColors.active,
      (config, value) => config.withCursorColors(config.cursorColors.copy(active = value))
    ),
    named("editor.cursor.inactive_color", "cursorInactiveColor", "cursor.inactive.color", "cursor_inactive_color")(
      color.orEmpty
    )(
      _.cursorColors.inactive,
      (config, value) => config.withCursorColors(config.cursorColors.copy(inactive = value))
    ),
    field("editor.cursor.blink_timeout_ms")(long.atLeast(0L))(
      _.cursorConfig.blinkTimeoutMillis,
      (config, value) => config.withCursorBlinkTimeoutMillis(value)
    ),
    // -- Interface -------------------------------------------------------------------------------------------------------
    named("ui.density", "interfaceDensity", "interface.density", "interface_density")(
      enumerated(
        InterfaceDensity.values,
        InterfaceDensity.fromConfigKey,
        _.configKey,
        text => InterfaceDensity.values.find(_.toString == text)
      )
    )(_.interfaceDensity, (config, value) => config.withInterfaceDensity(value)),
    named("ui.element_gap", "uiElementGap", "ui.element.gap", "ui_element_gap")(
      double
        .between(AppConfig.MinUiElementGap, AppConfig.MaxUiElementGap)
        .orAuto
    )(_.uiElementGap, (config, value) => config.withUiElementGap(value)),
    named("ui.outline_thickness", "uiOutlineThicknessPx", "ui.outline.thickness", "ui_outline_thickness")(
      int.between(AppConfig.MinUiOutlineThicknessPx, AppConfig.MaxUiOutlineThicknessPx)
    )(_.uiOutlineThicknessPx, (config, value) => config.withUiOutlineThicknessPx(value)),
    // Not `filtered`: an out-of-range radius is clamped to the nearest bound, and `ConfigManager.invalidEntry` reports it.
    named("ui.corner_radius", "uiCornerRadiusPx", "ui.corner.radius", "ui_corner_radius")(
      int
        .mapped(AppConfig.clampUiCornerRadiusPx, radius => radius)
        .bounded(AppConfig.MinUiCornerRadiusPx, AppConfig.MaxUiCornerRadiusPx)
    )(_.uiCornerRadiusPx, (config, value) => config.withUiCornerRadiusPx(value)),
    field("ui.docked_corner_style")(enumerated(DockedCornerStyle.values, DockedCornerStyle.fromConfigKey, _.configKey))(
      _.dockedCornerStyle,
      (config, value) => config.withDockedCornerStyle(value)
    ),
    field("ui.pane_header_corners")(enumerated(PaneHeaderCorners.values, PaneHeaderCorners.fromConfigKey, _.configKey))(
      _.paneHeaderCorners,
      (config, value) => config.withPaneHeaderCorners(value)
    ),
    field("ui.panel_title_style")(enumerated(PanelTitleStyle.values, PanelTitleStyle.fromConfigKey, _.configKey))(
      _.interfaceConfig.panelTitleStyle,
      (config, value) => config.withPanelTitleStyle(value)
    ),
    field("ui.start_page")(enumerated(StartPageStyle.values, StartPageStyle.fromConfigKey, _.configKey))(
      _.interfaceConfig.startPage,
      (config, value) => config.withStartPageStyle(value)
    ),
    field("ui.pane_header_style")(enumerated(PaneHeaderStyle.values, PaneHeaderStyle.fromConfigKey, _.configKey))(
      _.interfaceConfig.paneHeaderStyle,
      (config, value) => config.withPaneHeaderStyle(value)
    ),
    field("ui.list_rows")(enumerated(ListRows.values, ListRows.fromConfigKey, _.configKey))(
      _.listRows,
      (config, value) => config.withListRows(value)
    ),
    field("ui.file_name.pane_header")(boolean)(
      _.interfaceConfig.fileNamePlaces.paneHeader,
      (config, value) => config.withFileNamePlaces(_.copy(paneHeader = value))
    ),
    field("ui.file_name.tab")(boolean)(
      _.interfaceConfig.fileNamePlaces.tab,
      (config, value) => config.withFileNamePlaces(_.copy(tab = value))
    ),
    field("ui.file_name.window_title")(boolean)(
      _.interfaceConfig.fileNamePlaces.windowTitle,
      (config, value) => config.withFileNamePlaces(_.copy(windowTitle = value))
    ),
    field("ui.readout.enabled")(boolean)(
      _.interfaceConfig.readout.enabled,
      (config, value) => config.withReadoutEnabled(value)
    ),
    field("ui.readout.rest_ms")(long.atLeast(0L))(
      _.interfaceConfig.readout.restMillis,
      (config, value) => config.withReadoutRestMillis(value)
    ),
    field("ui.file_dialog")(enumerated(FileDialogMode.values, FileDialogMode.fromConfigKey, _.configKey))(
      _.fileDialogMode,
      (config, value) => config.withFileDialogMode(value)
    ),
    field("ui.layout")(
      enumerated(UiLayout.values, UiLayout.fromConfigKey, _.configKey, text => UiLayout.values.find(_.toString == text))
    )(_.uiLayout, (config, value) => config.withUiLayout(value)),
    field("ui.menu_bar")(
      enumerated(
        MenuBarMode.values,
        MenuBarMode.fromConfigKey,
        _.configKey,
        text => MenuBarMode.values.find(_.toString == text)
      )
    )(_.menuBarMode, (config, value) => config.withMenuBarMode(value)),
    field("ui.menu_bar_letters")(
      enumerated(MenuLetterUnderline.values, MenuLetterUnderline.fromConfigKey, _.configKey)
    )(
      _.menuLetterUnderline,
      (config, value) => config.withMenuLetterUnderline(value)
    ),
    panelEscapeTarget(AppMode.Code),
    panelEscapeTarget(AppMode.Prose),

    // -- Window ----------------------------------------------------------------------------------------------------------
    named("window.chrome", "windowChromeMode", "window.chrome.mode", "window_chrome", "window_chrome_mode")(
      enumerated(
        WindowChromeMode.values,
        WindowChromeMode.fromConfigKey,
        _.configKey,
        text => WindowChromeMode.values.find(_.toString == text)
      )
    )(_.windowChromeMode, (config, value) => config.withWindowChromeMode(value)),
    // #1316: no preferred size to update yet means there is nothing to update -- inventing the other dimension made a
    // width-only edit fabricate a height nobody asked for.
    named("window.preferred.width", "preferredWindowWidth", "window_preferred_width")(
      int.flooredAt(PreferredWindowSize.MinWidth).orEmpty
    )(
      _.preferredWindowSize.map(_.width),
      (config, value) =>
        value.fold(config)(width =>
          config.preferredWindowSize.fold(config)(size => config.withPreferredWindowSize(size.copy(width = width)))
        )
    ),
    named("window.preferred.height", "preferredWindowHeight", "window_preferred_height")(
      int.flooredAt(PreferredWindowSize.MinHeight).orEmpty
    )(
      _.preferredWindowSize.map(_.height),
      (config, value) =>
        value.fold(config)(height =>
          config.preferredWindowSize.fold(config)(size => config.withPreferredWindowSize(size.copy(height = height)))
        )
    )
  )
