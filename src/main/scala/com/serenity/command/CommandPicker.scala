package com.serenity.command

import com.serenity.command.menu.{MenuEntry, MenuSpec}
import com.serenity.state.models.{ListChoice, ListPicker, PickerSource}
import com.serenity.ui.layout.KeyHintVocabulary
import com.serenity.ui.widget.TextField

/** The command palette as a [[ListPicker]] (#2577): the same results the palette lists, as choices. */
object CommandPicker:

  val Title: String     = "Commands"
  val NoMatches: String = "No matching commands"

  /** The section weak matches are listed under, after every section of strong ones. */
  val OtherMatches: String = "Other matches"

  /** The section that opens an empty query when commands have been run: the most recent of them. */
  val Recent: String = "Recent"

  /** The sections of an empty query, in the menu bar's order, Settings last. */
  private val MenuOrder: List[CommandCategory] =
    List(
      CommandCategory.File,
      CommandCategory.Edit,
      CommandCategory.View,
      CommandCategory.Project,
      CommandCategory.Settings
    )

  /** Each command's place in the menu bar, read left to right and down each menu, submenus where they sit. Every
    * platform's menus list their shared commands in the same order, so one platform's serves them all.
    */
  private val MenuRank: Map[CommandId, Int] =
    def ids(entries: List[MenuEntry]): List[CommandId] =
      entries.flatMap {
        case MenuEntry.Item(id)             => List(id)
        case MenuEntry.Submenu(_, children) => ids(children)
        case _                              => Nil
      }
    ids(MenuSpec.forOs("linux").menus.flatMap(_._2)).distinct.zipWithIndex.toMap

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
      .copy(
        countResults = runner.resultCount,
        countIsLowerBound = term.nonEmpty && reachedCap(found),
        inlineCompletion = runner.inlineCompletion,
        bar = runner.paletteBar
      )

  def choices(runner: CommandRunner, registry: CommandRegistry, term: String): Vector[ListChoice] =
    choicesFrom(runner.updateSearchTerm(term)(using registry), term)

  private def choicesFrom(found: CommandRunner, term: String): Vector[ListChoice] =
    val listed =
      found.visibleItems.toVector.flatMap(item => choiceFor(found, term)(item).map(_ -> isStrongItem(item, term)))
    val matched =
      if found.underlineMatches && term.trim.nonEmpty then
        listed.map((choice, strong) =>
          choice.copy(matched = CommandRunnerSearch.matchedIndices(term, choice.label)) -> strong
        )
      else listed
    if !found.sectionHeadings then matched.map(_._1)
    else if term.trim.isEmpty then browsed(matched.map(_._1), found.commandUsage, found.recentCount)
    else grouped(matched)

  /** Before anything is typed: up to `recentCount` (`ui.palette.recent_count`) of the most recently run commands under
    * [[Recent]], then every other choice under its section, sections in the menu bar's order with Settings last, each
    * listing its menu's entries in the menu's order, then the commands no menu holds in the order listed.
    */
  private def browsed(choices: Vector[ListChoice], usage: Map[CommandId, Int], recentCount: Int): Vector[ListChoice] =
    val recentIds = usage.toList.sortBy((_, generation) => -generation).take(recentCount).map(_._1)
    val recent    = recentIds.flatMap(id => choices.find(choice => CommandId(choice.action.name) == id)).toVector
    val rest      = choices.filterNot(recent.contains)
    val ordered   = MenuOrder ++ CommandCategory.values.filterNot(MenuOrder.contains)
    recent.map(_.copy(section = Some(Recent))) ++
      ordered.flatMap(category =>
        rest
          .filter(_.action.category == category)
          .sortBy(choice => MenuRank.getOrElse(CommandId(choice.action.name), Int.MaxValue))
          .map(_.copy(section = Some(category.label)))
      )

  /** The strong choices under their sections, each section's in ranked order, sections in the order of their best: the
    * top choice stays first. The weak ones follow under [[OtherMatches]], in ranked order, so no weak choice is listed
    * ahead of a strong one.
    */
  private def grouped(choices: Vector[(ListChoice, Boolean)]): Vector[ListChoice] =
    val (strong, weak) = choices.partition(_._2)
    val sectioned      = strong.map((choice, _) => choice.copy(section = Some(choice.action.category.label)))
    sectioned.map(_.section).distinct.flatMap(section => sectioned.filter(_.section == section)) ++
      weak.map((choice, _) => choice.copy(section = Some(OtherMatches)))

  /** A settings hit always; a command as [[isStrong]] says, whatever its section. */
  private def isStrongItem(item: CommandSurfaceItem, term: String): Boolean =
    item match
      case CommandSurfaceItem.CommandItem(command, _) => isStrong(command, term)
      case _                                          => true

  /** Any command before anything is typed, one whose label the query matches at least as a substring, or one the query
    * names exactly, id or label. Any other match on its id or description is weak here, though the palette ranks it as
    * strong: nothing on the row shows why it is listed, so it waits under [[OtherMatches]].
    */
  private def isStrong(action: Command, term: String): Boolean =
    term.trim.isEmpty || CommandRunnerSearch.fuzzyScore(term, action.label).exists(_ >= StrongScore) ||
      CommandRunnerSearch.isExactCommandMatch(action, term)

  /** The score of a substring hit, the lowest the palette counts as a strong match. */
  private val StrongScore = 700.0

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
    * unless it is listed under its section's heading, which names it.
    */
  private def searchedKey(runner: CommandRunner, term: String, command: Command): String =
    val underItsHeading = runner.sectionHeadings && isStrong(command, term)
    (Option.when(term.nonEmpty && !underItsHeading)(command.category.label).toList ++ runner.bindingFor(command))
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
    ListChoice(label, Some(detail), open, hint = value, columns = true, completable = false)
