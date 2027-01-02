package com.serenity.command

/** The command palette's own navigation state: search text, the ranked results it produces, and which one is selected.
  * Introduced as Stage 2 of the command-runner interaction-model rework (issue #931) to split the palette concern out
  * of `CommandRunner`'s shared mode-flag grab-bag -- mirrors how Stage 1 (issue #1059) gave the settings surface its
  * own `SettingsSurfaceState` rather than a further pile of fields on the same class. This is `CommandRunner`'s sole
  * storage for search/select/results now -- see `CommandRunnerSurface` below.
  *
  * Deliberately carries no `activeCategory` -- the category-switcher UI it once drove is retired in favor of the
  * registry's fuzzy search (`CommandRegistry.searchCommands`); each result still carries its own `Command.category` for
  * rendering as a quiet inline tag, but there is no separate navigation mode for it any more.
  */
final case class CommandPaletteState(
    searchTerm: String = "",
    selectedIndex: Int = 0,
    filteredCommands: List[Command] = Nil
)

/** `CommandRunner`'s sole navigation storage (issue #931, Stage 2): the whole former mode-flag grab-bag --
  * `mode`/`isSettingsSurface`, and the bare `searchTerm`/`selectedIndex`/`filteredCommands`/`activeSettingsSurface`
  * fields that sat alongside it -- lives here now, not duplicated as parallel `CommandRunner` fields.
  *
  * `Settings` carries its own `root: CommandPaletteState` alongside `drilled: Option[SettingsSurfaceState]`, not a bare
  * `SettingsSurfaceState`: the dedicated Settings surface has a real "open, but nothing drilled into yet" state --
  * browsing the top-level settings groups, or searching them -- and `SettingsPage` has no case for "no page", by design
  * (see `SettingsSurfaceState`'s own doc: it always has a current page once it exists at all). Reusing
  * `CommandPaletteState`'s search/select shape for that root state (rather than inventing a second near-identical type)
  * means both roots -- the palette's and the settings surface's -- are searched and navigated by the exact same
  * mechanics; `root.filteredCommands` is simply unused there (settings search goes through
  * `CommandRunnerSettingsIndex.matchingSettingsResults` instead).
  *
  * A group entered from either root carries that root forward as `drilled`'s sibling `root` field, so the search that
  * led to it (if any) survives while drilled in -- `CommandRunnerReducerSpec`'s "open the matched settings leaf without
  * filtering away its context" depends on exactly this. Escaping back out of the *last* drilled level always lands on a
  * bare `Settings(root, drilled = None)`, i.e. the settings-root view -- including when the group was reached via a
  * `Palette` search rather than `CommandRunner.openSettings`. The pre-migration code (`mode` and
  * `activeSettingsSurface` as independent fields) could instead restore the original `Palette` view in that one case;
  * no test exercised it, and reproducing it faithfully needs a fourth state (`Palette` searched, then drilled, then
  * popped back to that same `Palette`) that this migration deliberately does not add -- a documented simplification,
  * not an oversight (see the PR notes).
  */
enum CommandRunnerSurface:
  case Palette(state: CommandPaletteState = CommandPaletteState())
  case Settings(root: CommandPaletteState = CommandPaletteState(), drilled: Option[SettingsSurfaceState] = None)

  // A flat, non-drillable, non-searchable list of toggleable changes a UI preset would make (issue: preset
  // diff-toggle UI). `state` carries only `selectedIndex` -- reused rather than a bespoke shape purely so the
  // generic `rootState`/`withRootSelectedIndex`/`moveSelection` navigation `Palette` already uses works unchanged;
  // `searchTerm`/`filteredCommands` are never read for this case. Which changes are actually toggled off lives on
  // `CommandRunner.toggleSelections`, the same override map `ToggleItem` already uses everywhere else -- not
  // duplicated here.
  //
  // The same list serves a config file that pins chrome a layout would change (`PresetDiffPurpose.SwitchLayout`): each
  // change is then a pinned key, checked while the layout replaces it and unchecked while the user's value stays.
  case PresetDiffReview(
      presetName: String,
      changes: List[com.serenity.ui.presets.PresetChange],
      state: CommandPaletteState = CommandPaletteState(),
      purpose: PresetDiffPurpose = PresetDiffPurpose.ApplyPreset
  )

/** What confirming a [[CommandRunnerSurface.PresetDiffReview]] does with the changes still checked. */
enum PresetDiffPurpose:
  case ApplyPreset
  case SwitchLayout(layout: com.serenity.config.UiLayout)

  def header(name: String): String = this match
    case ApplyPreset     => s"Apply preset: $name"
    case SwitchLayout(_) => s"Use the $name layout (uncheck a setting to keep yours)"

  def confirmIntent(name: String, selectedKeys: List[String]): CommandIntent = this match
    case ApplyPreset => CommandIntent.UiPresets(UiPresetsIntent.ConfirmUiPresetDiffApply(name, selectedKeys))
    case SwitchLayout(layout) =>
      CommandIntent.Settings(
        SettingsIntent.InterfaceChrome(InterfaceChromeIntent.ConfirmUiLayoutOverride(layout, selectedKeys))
      )

  def confirmDescription(name: String): String = this match
    case ApplyPreset     => s"Apply the selected changes from $name"
    case SwitchLayout(_) => s"Use the $name layout for the selected settings"
