package com.serenity.command

import com.serenity.state.models.{ListChoice, ListPicker, PickerSource}
import com.serenity.ui.layout.KeyHintVocabulary
import com.serenity.ui.widget.TextField

/** The command palette as a [[ListPicker]] (#2577): the same results the palette lists, as choices. */
object CommandPicker:

  val Title: String     = "Commands"
  val NoMatches: String = "No matching commands"

  /** A picker over `runner`'s commands, which must already be activated in the context it opens from. */
  def opened(runner: CommandRunner, registry: CommandRegistry): ListPicker =
    searched(
      ListPicker(
        Title,
        com.serenity.ui.widget.Loadable.Loading(),
        query = Some(TextField()),
        footer = Some(KeyHintVocabulary.browse("run", "close")),
        countResults = runner.resultCount,
        source = Some(PickerSource.Commands(runner, registry))
      ),
      runner,
      registry
    )

  /** `picker` showing what its query finds among `runner`'s commands and settings, searched once. */
  def searched(picker: ListPicker, runner: CommandRunner, registry: CommandRegistry): ListPicker =
    val term  = picker.queryText
    val found = runner.updateSearchTerm(term)(using registry)
    picker
      .withChoices(choicesFrom(found, term), NoMatches)
      .copy(countIsLowerBound = term.nonEmpty && reachedCap(found))

  def choices(runner: CommandRunner, registry: CommandRegistry, term: String): Vector[ListChoice] =
    choicesFrom(runner.updateSearchTerm(term)(using registry), term)

  private def choicesFrom(found: CommandRunner, term: String): Vector[ListChoice] =
    val listed = found.visibleItems.toVector.flatMap(choiceFor(found, term))
    val matched =
      if found.underlineMatches && term.trim.nonEmpty then
        listed.map(choice => choice.copy(matched = CommandRunnerSearch.matchedIndices(term, choice.label)))
      else listed
    if found.sectionHeadings then
      grouped(matched.map(choice => choice.copy(section = Some(choice.action.category.label))))
    else matched

  /** Each section's choices together, keeping their ranked order, sections in the order of their best choice: the top
    * choice stays first.
    */
  private def grouped(choices: Vector[ListChoice]): Vector[ListChoice] =
    choices.map(_.section).distinct.flatMap(section => choices.filter(_.section == section))

  /** Whether the palette kept only its top commands or its top settings hits, so there may be more than it lists. */
  private def reachedCap(found: CommandRunner): Boolean =
    val settingHits = found.searchResults.settingsResults.count {
      case _: CommandSurfaceItem.SettingSearchItem => true
      case _                                       => false
    }
    val commandHits = found.surface match
      case CommandRunnerSurface.Palette(state) => state.filteredCommands.size
      case _                                   => 0
    commandHits >= CommandPaletteResults.MaxMatches || settingHits >= CommandRunnerSearch.MaximumSettingSearchResults

  private def choiceFor(runner: CommandRunner, term: String)(item: CommandSurfaceItem): Option[ListChoice] =
    item match
      case CommandSurfaceItem.CommandItem(command, disabledReason) =>
        Some(
          ListChoice(
            command.label,
            Some(command.description),
            command,
            hint = Option(searchedKey(runner, term, command)).filter(_.nonEmpty),
            disabledReason = disabledReason,
            columns = true
          )
        )
      case setting: CommandSurfaceItem.SettingSearchItem =>
        Some(
          settingChoice(
            setting.label,
            setting.breadcrumb,
            setting.effectiveValue,
            setting.targetGroupId,
            Some(setting.targetItemId),
            term
          )
        )
      case group: CommandSurfaceItem.GroupItem =>
        val path = runner.settingsGroupBreadcrumbLabels(group.id)
        Some(settingChoice(path.mkString(" > "), group.hint.getOrElse("Settings"), None, group.id, None, term))
      case _: CommandSurfaceItem.OptionItem | _: CommandSurfaceItem.ToggleItem | _: CommandSurfaceItem.InputItem =>
        None

  /** While searching, a command names its category ahead of its key, since results from every category are mixed --
    * unless they are listed under section headings, which name it.
    */
  private def searchedKey(runner: CommandRunner, term: String, command: Command): String =
    (Option.when(term.nonEmpty && !runner.sectionHeadings)(command.category.label).toList ++ runner.bindingFor(command))
      .mkString("  ")

  /** Picking a settings hit opens the settings view drilled to it, as the palette's Enter on that hit does. Its command
    * is not in the registry, so picking it is not recorded as a recent command -- also as today.
    */
  private def settingChoice(
    label: String,
    detail: String,
    value: Option[String],
    groupId: String,
    itemId: Option[String],
    term: String
  ): ListChoice =
    val open = Command.typed(
      name = s"open-settings-at:$groupId${itemId.fold("")(item => s"/$item")}",
      description = detail,
      intent =
        CommandIntent.Settings(SettingsIntent.General(GeneralSettingsIntent.OpenSettingsAt(groupId, itemId, term))),
      category = CommandCategory.Settings,
      label = label
    )
    ListChoice(label, Some(detail), open, hint = value, columns = true)
