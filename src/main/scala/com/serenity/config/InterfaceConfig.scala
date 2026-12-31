package com.serenity.config

enum InterfaceDensity:
  case Compact
  case Comfortable
  case Spacious

  def configKey: String =
    this match
      case Compact     => "compact"
      case Comfortable => "comfortable"
      case Spacious    => "spacious"

object InterfaceDensity:

  def fromConfigKey(value: String): Option[InterfaceDensity] =
    value.trim.toLowerCase match
      case "compact"     => Some(InterfaceDensity.Compact)
      case "comfortable" => Some(InterfaceDensity.Comfortable)
      case "spacious"    => Some(InterfaceDensity.Spacious)
      case _             => None

final case class InterfaceDensityMetrics(
    gutterHeight: Int,
    overlayGapRows: Int,
    commandSurfaceMaxHeight: Int,
    commandSurfaceMinHeight: Int,
    commandSurfaceVerticalPadding: Int,
    // issue #1046: the command palette's per-item row spacing, unified onto the same one density control as
    // `commandSurfaceMaxHeight`/`overlayGapRows` rather than a separate `command_runner.item_gap_rows` knob that
    // defaulted to a flat 0.0 regardless of density.
    itemGapRows: Double,
    // issue #1046 (review follow-up): the command palette's default visible-row count, completing the same
    // density unification for `command_runner.visible_rows` -- an explicit override still wins (via
    // `AppConfig.effectiveCommandRunnerVisibleRows`), but an absent one now derives `commandSurfaceMaxHeight`
    // through the same `SurfaceFrameLayout.frameHeightForItemRows` formula an explicit row count already used,
    // rather than that fixed height being the only path available. Chosen to reproduce `commandSurfaceMaxHeight`
    // exactly at each density (verified in `InterfaceConfigSpec`), so this is not a behavior change for existing
    // configs.
    visibleRows: Int
)

object InterfaceDensityMetrics:

  def forDensity(density: InterfaceDensity): InterfaceDensityMetrics =
    density match
      case InterfaceDensity.Compact =>
        InterfaceDensityMetrics(
          gutterHeight = 1,
          overlayGapRows = 0,
          commandSurfaceMaxHeight = 6,
          commandSurfaceMinHeight = 3,
          commandSurfaceVerticalPadding = 2,
          itemGapRows = 0.0,
          visibleRows = 2
        )
      case InterfaceDensity.Comfortable =>
        InterfaceDensityMetrics(
          gutterHeight = 1,
          overlayGapRows = 1,
          commandSurfaceMaxHeight = 10,
          commandSurfaceMinHeight = 6,
          commandSurfaceVerticalPadding = 3,
          itemGapRows = 0.0,
          visibleRows = 3
        )
      case InterfaceDensity.Spacious =>
        InterfaceDensityMetrics(
          gutterHeight = 2,
          overlayGapRows = 2,
          commandSurfaceMaxHeight = 12,
          commandSurfaceMinHeight = 8,
          commandSurfaceVerticalPadding = 4,
          itemGapRows = 1.0,
          visibleRows = 3
        )

final case class InterfaceConfig(
    density: InterfaceDensity = InterfaceDensity.Comfortable,
    // `None` means the user never set this: resolved by a surface-aware default (GUI a cell of breathing room, TUI
    // the flush-to-edge density it always had), rather than baking either surface's default in here -- see
    // `AppState.effectiveUiElementGap`. `Some` is honoured on both surfaces unchanged.
    elementGap: Option[Double] = None,
    outlineThicknessPx: Int = 2,
    cornerRadiusPx: Int = 12,
    dockedCornerStyle: DockedCornerStyle = DockedCornerStyle.Floating,
    paneHeaderCorners: PaneHeaderCorners = PaneHeaderCorners.Rounded,
    menuBar: MenuBarMode = MenuBarMode.Hidden,
    menuLetterUnderline: MenuLetterUnderline = MenuLetterUnderline.OnAlt,
    fileDialog: FileDialogMode = FileDialogMode.Auto,
    // The field's own default is the conventional layout, like the chrome settings it stands for; what a fresh install
    // gets is `AppConfig.default`, built by `LayoutPreset`.
    layout: UiLayout = UiLayout.Conventional,
    readout: ReadoutConfig = ReadoutConfig(),
    paneHeaderStyle: PaneHeaderStyle = PaneHeaderStyle.Quiet,
    listRows: ListRows = ListRows.Auto,
    fileNamePlaces: FileNamePlaces = FileNamePlaces(),
    panelTitleStyle: PanelTitleStyle = PanelTitleStyle.Bold,
    startPage: StartPageStyle = StartPageStyle.Default
):

  def normalized: InterfaceConfig =
    copy(
      elementGap = elementGap.map(AppConfig.clampUiElementGap),
      outlineThicknessPx = AppConfig.clampUiOutlineThicknessPx(outlineThicknessPx),
      cornerRadiusPx = AppConfig.clampUiCornerRadiusPx(cornerRadiusPx)
    )

final case class InputConfig(
    hotkeyConfig: HotkeyConfig = HotkeyConfig(),
    focusedKeymapConfig: FocusedKeymapConfig = FocusedKeymapConfig(),
    // Lines a single wheel notch scrolls. Three is the platform convention (`java.awt.event.MouseWheelEvent`'s own
    // unit-scroll default, and what most terminals send per notch), but it is a matter of taste and pointing device.
    wheelScrollLines: Int = 3,
    panelEscapeReturnsTo: PerMode[PanelEscapeTarget] = PerMode.both(PanelEscapeTarget.Editor),
    summon: SummonConfig = SummonConfig(),
    explorerOpenMode: ExplorerOpenMode = ExplorerOpenMode.SingleClick,
    // Linux only (#3143): selecting copies to the primary selection and a middle click pastes it.
    primarySelection: Boolean = true
):

  def normalized: InputConfig =
    copy(wheelScrollLines = AppConfig.clampWheelScrollLines(wheelScrollLines))
