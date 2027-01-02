package com.serenity.command

import com.serenity.config.*
import com.serenity.frontend.FrontendCapabilities
import com.serenity.project.ProjectPresence
import com.serenity.ui.presets.UiPreset

/** `CommandRunner` methods for the overlay's lifecycle -- activating and deactivating it, rebuilding its config-
  * derived state, and the palette's visible-window computation. Split out of `CommandRunner` to keep both under the
  * architecture size targets -- see that class's doc.
  */
private[command] trait CommandRunnerLifecycle:
  self: CommandRunner =>

  /** Activate the command runner with given registry and config.
    *
    * `capabilities` is not carried by `config` (see `AppState.Runtime.capabilities`'s doc) -- callers pass it
    * separately from `state.runtime.capabilities` so settings rendering can hide/annotate controls that are inert in
    * cell space, and `CommandRunnerReducer.assignRecordedBinding` can warn on the negotiated keyboard tier (#1194).
    */
  def activate(
    registry: CommandRegistry,
    config: AppConfig,
    capabilities: FrontendCapabilities = FrontendCapabilities.gui,
    context: CommandRunnerContext = CommandRunnerContext.empty
  ): CommandRunner =
    copy(
      isActive = true,
      surface = CommandRunnerSurface.Palette(CommandPaletteState(filteredCommands = registry.getAllCommands)),
      optionSelections = currentSelections(config),
      inputItems = currentInputs(config, capabilities),
      commandBindings = CommandRunner.commandBindings(config),
      capabilities = capabilities,
      statusSegments = config.statusLine.segments,
      groupPreviews = config.surfaceConfig.settingsGroupPreviews,
      resultCount = config.surfaceConfig.paletteResultCount,
      underlineMatches = config.surfaceConfig.paletteUnderlineMatches,
      sectionHeadings = config.surfaceConfig.paletteSectionHeadings,
      recentCount = config.surfaceConfig.paletteRecentCount,
      inlineCompletion = config.surfaceConfig.completesInline,
      paletteBar = config.surfaceConfig.paletteStyle == PaletteStyle.Bar,
      listRowShape = ListRowShape.forSetting(config.listRows, config.interfaceDensity),
      context = context.copy(previousFontSizes = config.editorConfig.fontConfig.previousSizes)
    ).withSearchCacheRefreshed.syncEditMode

  // The generated rows are added here and not in the two builders, which each preset's page also calls for its own
  // config: those pages show none of them.
  private def currentSelections(config: AppConfig): Map[String, Int] =
    CommandRunnerOptionSelections.default(config, fontFamilies) ++ CommandRunnerSettingsGenerated.selections(config)

  private def currentInputs(
    config: AppConfig,
    capabilities: FrontendCapabilities
  ): List[CommandSurfaceItem.InputItem] =
    CommandRunnerSettingsInputItems.build(config, capabilities) ++ CommandRunnerSettingsGenerated.inputItems(config)

  /** Rebuild input items from a new config (called after a setting is applied) */
  def updateInputItems(config: AppConfig): CommandRunner =
    copy(
      inputItems = currentInputs(config, capabilities),
      optionSelections = currentSelections(config),
      commandBindings = CommandRunner.commandBindings(config),
      statusSegments = config.statusLine.segments,
      groupPreviews = config.surfaceConfig.settingsGroupPreviews,
      resultCount = config.surfaceConfig.paletteResultCount,
      underlineMatches = config.surfaceConfig.paletteUnderlineMatches,
      sectionHeadings = config.surfaceConfig.paletteSectionHeadings,
      recentCount = config.surfaceConfig.paletteRecentCount,
      inlineCompletion = config.surfaceConfig.completesInline,
      paletteBar = config.surfaceConfig.paletteStyle == PaletteStyle.Bar,
      listRowShape = ListRowShape.forSetting(config.listRows, config.interfaceDensity),
      context = context.copy(previousFontSizes = config.editorConfig.fontConfig.previousSizes)
    ).withSearchCacheRefreshed.syncEditMode.normalizeSubmenuEditMode

  def withUiPresetNames(names: List[String]): CommandRunner =
    withUiPresetPreviews(CommandRunnerSettingsItems.normalizedUiPresetNames(names).map(UiPreset.Preview.fromName))

  def withUiPresetPreviews(previews: List[UiPreset.Preview]): CommandRunner =
    copy(
      uiPresetPreviews = CommandRunnerSettingsItems.normalizedUiPresetPreviews(previews),
      optionSelections = CommandRunnerSettingsPresetScope.withoutScopedSelections(optionSelections)
    ).withSearchCacheRefreshed.syncEditMode.normalizeSubmenuEditMode

  def withProjectPresence(presence: ProjectPresence): CommandRunner =
    copy(context = context.copy(projectPresence = presence)).withSearchCacheRefreshed

  def deactivate: CommandRunner =
    copy(
      isActive = false,
      surface = CommandRunnerSurface.Palette(),
      optionSelections = Map.empty,
      inputItems = List.empty,
      editingItemId = None,
      editingText = "",
      recordingItemId = None,
      submenuSelections = Map.empty,
      uiPresetPreviews = Nil,
      editingPresetName = None,
      statusSegments = Nil,
      context = CommandRunnerContext.empty
    )

  /** Enter edit mode on the currently selected InputItem, or clear edit state otherwise */
  def syncEditMode: CommandRunner =
    selectedItem match
      case Some(item: CommandSurfaceItem.InputItem) if editingItemId.contains(item.id) =>
        this
      case Some(item: CommandSurfaceItem.InputItem) =>
        copy(editingItemId = Some(item.id), editingText = item.currentValue)
      case _ if editingItemId.isEmpty && editingText.isEmpty =>
        this
      case _ =>
        copy(editingItemId = None, editingText = "")

  def normalizeSubmenuEditMode: CommandRunner =
    activeSettingsSurface match
      case Some(surface) =>
        val groupId = surface.current.groupId
        val items   = filteredPageItems(surface.current, submenuItems(groupId))
        val stillEditingAnExistingItem = surface.current match
          case editing: SettingsPage.Editing =>
            items.exists {
              case item: CommandSurfaceItem.InputItem => item.id == editing.itemId
              case _                                  => false
            }
          case _: SettingsPage.Group => false
        if stillEditingAnExistingItem then this
        else
          withDrilledSettingsSurface(
            surface.copy(current =
              SettingsPage.Group(groupId, pageSelectedIndex(surface.current), surface.current.searchTerm)
            )
          )
      case None =>
        this

  def updateSubmenuSearch(term: String): CommandRunner =
    activeSettingsSurface match
      case Some(surface) =>
        // Searching always exits edit mode and resets the index, and is always scoped to a Group page.
        withDrilledSettingsSurface(surface.copy(current = SettingsPage.Group(surface.current.groupId, 0, term)))
      case None =>
        this

  /** Get commands to display based on selected index and viewport */
  def visibleCommands: List[Command] =
    val visibleCount = 5
    val items        = visibleItems
    if items.length <= visibleCount then items.collect { case CommandSurfaceItem.CommandItem(command, _) => command }
    else
      val halfVisible  = visibleCount / 2
      val targetOffset = selectedIndex - halfVisible
      val offset       = math.max(0, math.min(targetOffset, items.length - visibleCount))
      items.slice(offset, offset + visibleCount).collect { case CommandSurfaceItem.CommandItem(command, _) => command }

  /** Check if there are more commands beyond visible ones */
  def hasMoreCommands: Boolean = visibleItems.length > 5
