package com.serenity.command

import com.serenity.config.StatusSegment
import com.serenity.frontend.FrontendCapabilities
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.presets.UiPreset

/** The settings tree and its pre-normalised search haystacks, built from `inputs` and nothing else (#1854).
  *
  * A plain class rather than a case class: its lazy members are the whole point, and they only pay off because a
  * `CommandRunner.copy` carries this instance by reference -- unlike a lazy val on the runner itself, which every copy
  * starts again from scratch.
  */
final class CommandRunnerSettingsIndex(val inputs: CommandRunnerSettingsIndex.Inputs):
  import CommandRunnerSettingsIndex.*

  lazy val settingsGroups: List[CommandSurfaceItem.GroupItem] =
    CommandRunnerSettingsGroups.build(
      optionSelections = inputs.optionSelections,
      inputItems = inputs.inputItems,
      uiPresetPreviews = inputs.uiPresetPreviews,
      editingPresetName = inputs.editingPresetName,
      capabilities = inputs.capabilities,
      fontFamilies = inputs.fontFamilies,
      statusSegments = inputs.statusSegments,
      context = inputs.context
    )

  private lazy val searchableGroups: List[SearchableGroup] =
    distinctGroupsBelow(settingsGroups).map(SearchableGroup.from)

  // A preset page's copy of a setting is never offered on its own, and nor is a per-role font size row, whose size the
  // Font Sizes group offers (#2405).
  private lazy val searchableLeaves: List[SettingLeaf] =
    settingsGroups
      .flatMap(group => leavesOf(group, Nil, Nil))
      .filterNot(leaf => CommandRunnerSettingsPresetScope.isScopedItemId(leaf.item.id))
      .filterNot(leaf => CommandRunnerSettingsFontSizes.isListedInGroup(leaf.item.id))

  def matchingSettingsResults(term: String): List[CommandSurfaceItem] =
    val lowerTerm = CommandRunnerSearch.normalizedSearchTerm(term)
    if !CommandRunnerSearch.searchesSettings(term) then Nil
    else
      val exactGroup = exactSettingsGroup(lowerTerm).toList
      val groups     = matchingSettingsGroups(lowerTerm).filterNot(exactGroup.contains)
      exactGroup ++ matchingSettingLeaves(lowerTerm, anyGroupMatches = exactGroup.nonEmpty || groups.nonEmpty) ++ groups

  private def exactSettingsGroup(term: String): Option[CommandSurfaceItem.GroupItem] =
    def matches(group: SearchableGroup): Boolean = group.label == term || group.id == term
    // The preset-scoped copy of a group shares its label, so the global one wins whichever is met first in the tree.
    searchableGroups
      .filterNot(_.group.id.startsWith("settings-preset-"))
      .find(matches)
      .orElse(searchableGroups.find(matches))
      .map(_.group)

  // A group answers for its own name and hint only: its settings are listed themselves, above it. Its hint must hold
  // the query as written, since a hint is a sentence that holds many words. The global copy of a group comes before a
  // preset page's copy of the same group.
  private def matchingSettingsGroups(lowerTerm: String): List[CommandSurfaceItem.GroupItem] =
    val terms                  = lowerTerm.split(" ").filter(_.nonEmpty).toList
    def allMatch(text: String) = terms.nonEmpty && terms.forall(text.contains)
    def rank(searchable: SearchableGroup): Option[Int] =
      if searchable.label.startsWith(lowerTerm) then Some(0)
      else if allMatch(searchable.named) then Some(1)
      else Option.when(searchable.searchText.contains(lowerTerm))(2)
    searchableGroups.zipWithIndex
      .flatMap((searchable, index) =>
        rank(searchable).map(searchable.group -> (searchable.group.id.startsWith("settings-preset-"), _, index))
      )
      .sortBy(_._2)
      .map(_._1)

  // A setting found only in a generated explanation is listed only when nothing else is, a group included.
  private def matchingSettingLeaves(
    term: String,
    anyGroupMatches: Boolean
  ): List[CommandSurfaceItem.SettingSearchItem] =
    val terms = term.split(" ").filter(_.nonEmpty).toList
    val ranked = searchableLeaves
      .flatMap(leaf =>
        CommandRunnerSearch
          .settingSearchRank(leaf.haystack, term, terms)
          .map(leaf.searchItem -> choiceRank(leaf, term, _))
      )
    val better = ranked.filter(_._2 < CommandRunnerSearch.LastResortRank)
    (if better.nonEmpty || anyGroupMatches then better else ranked)
      .sortBy { case (item, rank) => (rank, item.breadcrumb, item.targetItemId) }
      .map(_._1)
      .distinctBy(_.targetItemId)
      .take(CommandRunnerSearch.MaximumSettingSearchResults)

object CommandRunnerSettingsIndex:

  /** Every runner field the settings tree is built from. Two runners with equal inputs share one index. */
  final case class Inputs(
      optionSelections: Map[String, Int],
      inputItems: List[CommandSurfaceItem.InputItem],
      uiPresetPreviews: List[UiPreset.Preview],
      editingPresetName: Option[String],
      capabilities: FrontendCapabilities,
      fontFamilies: FontLoader.FontFamilyCatalog,
      statusSegments: List[StatusSegment],
      context: CommandRunnerContext
  )

  final private case class SearchableGroup(
      group: CommandSurfaceItem.GroupItem,
      label: String,
      named: String,
      id: String,
      searchText: String
  )

  private object SearchableGroup:

    def from(group: CommandSurfaceItem.GroupItem): SearchableGroup =
      SearchableGroup(
        group = group,
        label = CommandRunnerSearch.normalizedSearchTerm(group.label),
        named = CommandRunnerSearch.normalizedSearchTerm(s"${group.label} ${CommandRunnerSearch.keywordsOf(group.id)}"),
        id = CommandRunnerSearch.normalizedSearchTerm(group.id),
        searchText = CommandRunnerSearch.directGroupSearchText(group)
      )

  final private case class SettingLeaf(
      item: CommandSurfaceItem,
      isPresetScoped: Boolean,
      isPickerChoice: Boolean,
      haystack: CommandRunnerSearch.SettingHaystack,
      searchItem: CommandSurfaceItem.SettingSearchItem
  )

  private def leavesOf(
    group: CommandSurfaceItem.GroupItem,
    ancestorIds: List[String],
    ancestorLabels: List[String]
  ): List[SettingLeaf] =
    group.children.flatMap {
      // A value picker given search keywords (Text Font) is listed as the setting row it is in its parent, so the
      // words for it find the row rather than only its choices, which count only by their exact names.
      case child: CommandSurfaceItem.GroupItem =>
        val pickerRow = isValuePickerGroup(child) && CommandRunnerSearch.keywordsOf(child.id).nonEmpty
        Option.when(pickerRow)(leafOf(group, child, ancestorIds, ancestorLabels)).toList ++
          leavesOf(child, ancestorIds :+ group.id, ancestorLabels :+ group.label)
      case child => List(leafOf(group, child, ancestorIds, ancestorLabels))
    }

  private def leafOf(
    group: CommandSurfaceItem.GroupItem,
    child: CommandSurfaceItem,
    ancestorIds: List[String],
    ancestorLabels: List[String]
  ): SettingLeaf =
    val breadcrumb     = (("Settings" :: ancestorLabels) :+ group.label).mkString(" > ")
    val isPresetScoped = ancestorIds.contains("settings-ui-presets") || group.id == "settings-ui-presets"
    SettingLeaf(
      item = child,
      isPresetScoped = isPresetScoped,
      isPickerChoice = isValuePickerGroup(group),
      haystack = CommandRunnerSearch.SettingHaystack.of(child, breadcrumb),
      searchItem = CommandSurfaceItem.SettingSearchItem(
        id = s"settings-search:${child.id}",
        targetGroupId = group.id,
        targetItemId = child.id,
        label = CommandRunnerSearch.itemLabel(child),
        breadcrumb = breadcrumb,
        effectiveValue = CommandRunnerSearch.itemEffectiveValue(child),
        sourceScope = if isPresetScoped then "Preset" else "Global",
        category = CommandCategory.Settings,
        hint = CommandRunnerSearch.itemHint(child)
      )
    )

  // A picker's choice (a font family, a buffer language) is one of its row's values: found by its exact name, as
  // "markdown" finds Buffer Language > Markdown, and otherwise only when nothing else is, so "Unifont" never crowds the
  // font settings out of a search for "font".
  private def choiceRank(leaf: SettingLeaf, term: String, rank: Int): Int =
    val exact = leaf.haystack.label == term || leaf.haystack.id == term
    if leaf.isPickerChoice && !exact then CommandRunnerSearch.LastResortRank else rank

  // issue #1060: a family-of-CommandItems picker (e.g. `code-font`, `rich-text-font-family`) is an inline value
  // editor embedded in its parent settings row, not an independent navigable settings section -- it has no children
  // of its own besides the option commands. Search should surface the real settings section that contains it (its
  // parent group), not let it outrank sections it happens to sit ahead of purely by tree position -- adding
  // `rich-text-font-family` as a search-matchable group in its own right, for instance, let it leapfrog "Prose Font"/
  // "Code Font" for a bare "font" query solely because Document & Writing precedes Typography in the settings tree.
  private def isValuePickerGroup(group: CommandSurfaceItem.GroupItem): Boolean =
    group.children.nonEmpty && group.children.forall {
      case _: CommandSurfaceItem.CommandItem => true
      case _                                 => false
    }

  private def distinctGroupsBelow(groups: List[CommandSurfaceItem.GroupItem]): List[CommandSurfaceItem.GroupItem] =
    def loop(level: List[CommandSurfaceItem.GroupItem]): List[CommandSurfaceItem.GroupItem] =
      level.filterNot(isValuePickerGroup) ++ level.flatMap { group =>
        loop(group.children.collect { case child: CommandSurfaceItem.GroupItem => child })
      }

    loop(groups).distinctBy(_.id)
