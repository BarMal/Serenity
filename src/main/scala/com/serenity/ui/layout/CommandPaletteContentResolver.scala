package com.serenity.ui.layout

import com.serenity.command.{
  Command,
  CommandCategory,
  CommandRunner,
  CommandSurfaceItem,
  FontIntent,
  SettingsIntent,
  SettingsPage,
  SettingsSurfaceState
}
import com.serenity.config.ListRowShape
import com.serenity.state.models.*

/** Resolves `SurfaceContent.CommandPalette` -- both the flat search/run palette and the settings surface it also hosts
  * -- into overlay rows. Split out of `SurfaceContentResolver` to keep that file's dispatcher readable -- see the doc
  * comment there.
  */
private[layout] object CommandPaletteContentResolver:

  def resolveCommandPalette(
    runner: com.serenity.command.CommandRunner,
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    itemGapRows: Double,
    itemTargetRows: Int,
    showKeyHints: Boolean
  ): ResolvedSurfaceContent =
    // Dispatch on `CommandRunnerSurface` (issue #931, Stage 2) rather than `isSettingsSurface`/
    // `activeSettingsSurface.isDefined` directly -- `Settings(_)` covers both entry points exactly as those two
    // conditions did (issue #1059: "one consistent settings experience regardless of entry point"), and is checked
    // first regardless of `isActive`, preserving this resolver's existing precedence (a settings-mode runner that
    // has since been deactivated still renders through `resolveSettingsSurface`, not the inactive placeholder below).
    runner.surface match
      case _: com.serenity.command.CommandRunnerSurface.Settings =>
        resolveSettingsSurface(runner, rect, itemGapRows, itemTargetRows, showKeyHints)
      case review: com.serenity.command.CommandRunnerSurface.PresetDiffReview =>
        resolvePresetDiffReview(runner, review, rect, mode, itemGapRows, itemTargetRows, showKeyHints)
      case com.serenity.command.CommandRunnerSurface.Palette(_) if !runner.isActive =>
        ResolvedSurfaceContent(SurfaceContentResolver.titleFor(mode, "Commands"))
      case com.serenity.command.CommandRunnerSurface.Palette(paletteState) =>
        // Category tabs are retired (issue #931): the header is always the live search box now, empty or not,
        // rather than switching to a category-switcher row when there's nothing typed yet.
        val header = Some(
          OverlayRow(
            plainText = s"search: ${paletteState.searchTerm}",
            cursorColumn = Some(s"search: ${paletteState.searchTerm}".length)
          )
        )

        val allItems = runner.visibleItems
        // Same capped, expand-in-place group preview as resolveSettingsSurface, for a settings group still sitting
        // in this mixed list (browsing the Settings tab before drilling into any group) -- issue #1059.
        val groupPreviewFull = groupPreviewRows(
          SettingsSurfaceState.shownPreviewRows(runner, allItems, runner.selectedIndex)
        )
        // The persistent key-hint row (issue #931, Stage 3) only ever shows when there is a list to navigate --
        // mirrors the existing dynamic footer's own `allItems.nonEmpty` gate.
        val hasKeyHint  = showKeyHints && allItems.nonEmpty
        val hasFooter   = allItems.nonEmpty || runner.statusMessage.nonEmpty
        val frameLayout = SurfaceFrameLayout.forContent(rect, SurfaceContent.CommandPalette(runner))
        // Capped to the same claim `itemWindow` itself enforces (issue #1548) -- see the note on
        // `resolveSettingsSurface`'s identical computation below.
        val groupPreview =
          groupPreviewFull.take(frameLayout.cappedReservedContentRows(allItems.size, groupPreviewFull.size))
        val itemWindow = frameLayout.itemWindow(
          itemCount = allItems.size,
          selectedIndex = runner.selectedIndex,
          hasHeader = true,
          hasFooter = hasFooter,
          reservedContentRows = groupPreview.size,
          itemGapRows = itemGapRows,
          itemTargetRows = itemTargetRows,
          hasKeyHint = hasKeyHint
        )
        val windowItems           = itemWindow.slice(allItems)
        val adjustedSelectedIndex = itemWindow.adjustedSelectedIndex(runner.selectedIndex)

        val rows = windowItems.zipWithIndex.flatMap {
          case (item, index) =>
            val selected = index == adjustedSelectedIndex
            val row = item match
              case CommandSurfaceItem.CommandItem(command, disabledReason) =>
                commandRow(
                  command,
                  selected,
                  runner.listRowShape,
                  searchCategory(runner, command),
                  runner.bindingFor(command),
                  disabledReason
                )
              case option: CommandSurfaceItem.OptionItem =>
                optionRow(option, selected, runner.listRowShape)
              case toggle: CommandSurfaceItem.ToggleItem =>
                toggleRow(toggle, runner.effectiveChecked(toggle), selected, runner.listRowShape)
              case item: CommandSurfaceItem.InputItem =>
                val editingText = if runner.editingItemId.contains(item.id) then Some(runner.editingText) else None
                settingsInputRow(item, selected, editingText, runner.listRowShape)
              case item: CommandSurfaceItem.SettingSearchItem =>
                settingSearchRow(item, selected, runner.listRowShape)
              case group: CommandSurfaceItem.GroupItem =>
                val groupLabel =
                  if runner.searchTerm.nonEmpty then runner.settingsGroupBreadcrumbLabels(group.id).mkString(" > ")
                  else group.label
                groupRow(groupLabel, group.hint, selected, runner.listRowShape)
            if selected then row :: groupPreview else List(row)
        }
        // issue #1049: a query that matches nothing used to fall through to a silent empty list (no rows, no
        // footer, no key hint) -- indistinguishable from the palette still loading or the query not having reached
        // it yet. An explicit row says so instead, exactly like every other genuinely-empty state (`Empty document`,
        // "no matches" list panels) already does elsewhere in this renderer.
        val noMatchesRow =
          Option.when(allItems.isEmpty && runner.searchTerm.nonEmpty)(OverlayRow("No matching commands"))
        // With the persistent row on, `footer` reverts to being purely the transient status-message slot -- the
        // dynamic hint text moves to `keyHintRow` and is no longer suppressed while a status message shows (issue
        // #931, Stage 3). With it off, `footer` keeps doing both jobs exactly as before.
        val footer =
          if showKeyHints then runner.statusMessage.map(OverlayRow(_))
          else
            runner.statusMessage
              .map(OverlayRow(_))
              .orElse(
                Option.when(allItems.nonEmpty)(
                  OverlayRow(commandPaletteFooter(runner, allItems.length))
                )
              )

        ResolvedSurfaceContent(
          title = SurfaceContentResolver.titleFor(mode, "Commands"),
          header = header,
          rows = noMatchesRow.fold(rows)(List(_)),
          footer = footer,
          keyHintRow = Option.when(hasKeyHint)(OverlayRow(paletteKeyHintText))
        )

  /** Renders `CommandRunnerSurface.PresetDiffReview`: a flat list, so this mirrors the `Palette`-active branch above
    * minus everything specific to searching/category prefixes/group breadcrumbs that a fixed, non-searchable list never
    * needs. Every row is a `ToggleItem` (one per pending change) or the trailing "Apply Selected Changes" `CommandItem`
    * -- `CommandRunner.presetDiffReviewItems` guarantees no other `CommandSurfaceItem` case ever reaches this surface,
    * but the match stays exhaustive rather than assuming that from outside this file.
    */
  private def resolvePresetDiffReview(
    runner: com.serenity.command.CommandRunner,
    review: com.serenity.command.CommandRunnerSurface.PresetDiffReview,
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    itemGapRows: Double,
    itemTargetRows: Int,
    showKeyHints: Boolean
  ): ResolvedSurfaceContent =
    val allItems    = runner.visibleItems
    val header      = Some(OverlayRow(plainText = review.purpose.header(review.presetName)))
    val hasKeyHint  = showKeyHints && allItems.nonEmpty
    val hasFooter   = allItems.nonEmpty || runner.statusMessage.nonEmpty
    val frameLayout = SurfaceFrameLayout.forContent(rect, SurfaceContent.CommandPalette(runner))
    val itemWindow = frameLayout.itemWindow(
      itemCount = allItems.size,
      selectedIndex = runner.selectedIndex,
      hasHeader = true,
      hasFooter = hasFooter,
      reservedContentRows = 0,
      itemGapRows = itemGapRows,
      itemTargetRows = itemTargetRows,
      hasKeyHint = hasKeyHint
    )
    val windowItems           = itemWindow.slice(allItems)
    val adjustedSelectedIndex = itemWindow.adjustedSelectedIndex(runner.selectedIndex)
    val rows = windowItems.zipWithIndex.map {
      case (item, index) =>
        val selected = index == adjustedSelectedIndex
        item match
          case CommandSurfaceItem.CommandItem(command, _) =>
            commandRow(command, selected, runner.listRowShape, binding = None)
          case toggle: CommandSurfaceItem.ToggleItem =>
            toggleRow(toggle, runner.effectiveChecked(toggle), selected, runner.listRowShape)
          case option: CommandSurfaceItem.OptionItem      => optionRow(option, selected, runner.listRowShape)
          case item: CommandSurfaceItem.InputItem         => settingsInputRow(item, selected, None, runner.listRowShape)
          case item: CommandSurfaceItem.SettingSearchItem => settingSearchRow(item, selected, runner.listRowShape)
          case group: CommandSurfaceItem.GroupItem => groupRow(group.label, group.hint, selected, runner.listRowShape)
    }
    val footer = runner.statusMessage
      .map(OverlayRow(_))
      .orElse(Option.when(review.changes.nonEmpty)(OverlayRow(s"${review.changes.size} change(s) pending")))
    ResolvedSurfaceContent(
      title = SurfaceContentResolver.titleFor(mode, "Commands"),
      header = header,
      rows = rows,
      footer = footer,
      keyHintRow = Option.when(hasKeyHint)(OverlayRow(paletteKeyHintText))
    )

  def resolveSettingsSurface(
    runner: com.serenity.command.CommandRunner,
    rect: LayoutRect,
    itemGapRows: Double,
    itemTargetRows: Int,
    showKeyHints: Boolean
  ): ResolvedSurfaceContent =
    val items         = runner.settingsSurfaceItems
    val selectedIndex = runner.settingsSurfaceSelectedIndex
    // Capped, expand-in-place group preview (issue #1059): when the selected row is itself a group, up to four of
    // its children render as indented, de-emphasized rows immediately under it, in this same list -- replacing the
    // second floating surface `CommandPaletteSubmenu` used to show for a hovered-but-not-yet-entered group.
    val groupPreviewFull = groupPreviewRows(SettingsSurfaceState.shownPreviewRows(runner, items, selectedIndex))
    val frameLayout      = SurfaceFrameLayout.forContent(rect, SurfaceContent.CommandPalette(runner))
    // The preview's actual row count is capped to whatever `itemWindow` itself will allow it to claim from the
    // shared sibling budget (issue #1548) -- without this, the rows built below (windowItems + groupPreview) would
    // outgrow the frame's real row budget once itemWindow's own cap reduces its reservation independently.
    val groupPreview = groupPreviewFull.take(frameLayout.cappedReservedContentRows(items.size, groupPreviewFull.size))
    val itemWindow = frameLayout.itemWindow(
      itemCount = items.size,
      selectedIndex = selectedIndex,
      hasHeader = true,
      hasFooter = true,
      reservedContentRows = groupPreview.size,
      itemGapRows = itemGapRows,
      itemTargetRows = itemTargetRows,
      hasKeyHint = showKeyHints
    )
    val adjustedSelectedIndex = itemWindow.adjustedSelectedIndex(selectedIndex)
    val rows = itemWindow.slice(items).zipWithIndex.flatMap {
      case (item, index) =>
        val selected = index == adjustedSelectedIndex
        val row = item match
          case CommandSurfaceItem.CommandItem(command, disabledReason) =>
            commandRow(
              command,
              selected,
              runner.listRowShape,
              binding = runner.bindingFor(command),
              disabledReason = disabledReason
            )
          case option: CommandSurfaceItem.OptionItem =>
            optionRow(option, selected, runner.listRowShape)
          case toggle: CommandSurfaceItem.ToggleItem =>
            toggleRow(toggle, runner.effectiveChecked(toggle), selected, runner.listRowShape)
          case item: CommandSurfaceItem.InputItem =>
            val editingText =
              runner.activeSettingsSurface
                .filter(_.current.editingItemId.contains(item.id))
                .map(_.current.draftText)
            settingsInputRow(item, selected, editingText, runner.listRowShape)
          case item: CommandSurfaceItem.SettingSearchItem =>
            settingSearchRow(item, selected, runner.listRowShape)
          case group: CommandSurfaceItem.GroupItem =>
            groupRow(group.label, group.hint, selected, runner.listRowShape)
        if selected then row :: groupPreview else List(row)
    }
    val searchTerm     = runner.activeSettingsSurface.fold(runner.searchTerm)(_.current.searchTerm)
    val noMatchesRow   = settingsNoMatchesRow(items, searchTerm)
    // Same footer/keyHintRow split as the palette above: with the persistent row on, `footer` is status-message-only
    // and the always-current key hint moves to `keyHintRow` (issue #931, Stage 3).
    val footer =
      if showKeyHints then runner.statusMessage.map(OverlayRow(_))
      else
        runner.statusMessage
          .map(OverlayRow(_))
          .orElse(
            Some(
              OverlayRow(
                KeyHintVocabulary.footer(
                  settingsEnterAction(runner, items.lift(selectedIndex)),
                  settingsEscapeAction(runner),
                  selectedIndex + 1,
                  items.length
                )
              )
            )
          )
    ResolvedSurfaceContent(
      title = Some("Settings"),
      header =
        Some(breadcrumbHeader(runner.settingsSurfaceBreadcrumbLabels, Option.when(searchTerm.nonEmpty)(searchTerm))),
      rows = rows ++ noMatchesRow,
      footer = footer,
      keyHintRow = Option.when(showKeyHints)(OverlayRow(settingsSurfaceKeyHintText(runner)))
    )

  /** Static key-hint text for the palette (issue #931, Stage 3) -- the palette's key semantics don't vary by selection
    * the way the settings surface's do, so unlike `settingsSurfaceKeyHintText` this needs no runner state.
    */
  private[layout] def paletteKeyHintText: String =
    KeyHintVocabulary.browse("run", "close")

  /** Key-hint text for whichever settings-surface state is actually active, matching the real reducer semantics
    * (`CommandRunnerReducer`) post Stage 1/2 rather than the dynamic footer's transient per-selection action word:
    *   - recording a keybinding: only Escape does anything (cancels the recording)
    *   - editing a value's text: typing edits it, Enter saves, Escape cancels the edit without navigating
    *   - browsing: arrow keys navigate, Enter does what it does on the selected row (`settingsEnterAction`), Escape
    *     closes at the root or backs out one level (`settingsEscapeAction`), and Left/Right cycle an `OptionItem` row's
    *     value in place
    */
  private[layout] def settingsSurfaceKeyHintText(runner: com.serenity.command.CommandRunner): String =
    runner.activeSettingsSurface.map(_.current) match
      case Some(editing: SettingsPage.Editing) if editing.recording.nonEmpty =>
        KeyHintVocabulary.recording
      case Some(_: SettingsPage.Editing) =>
        KeyHintVocabulary.editing
      case _ =>
        val items = runner.settingsSurfaceItems
        KeyHintVocabulary.browseRow(
          settingsEnterAction(runner, items.lift(runner.settingsSurfaceSelectedIndex)),
          settingsEscapeAction(runner),
          changesOptions = items.exists(changesInPlace)
        )

  /** What a Settings search that found nothing shows in place of its list, muted as the palette's notice is. */
  private[layout] def settingsNoMatchesRow(items: List[CommandSurfaceItem], searchTerm: String): Option[OverlayRow] =
    Option.when(items.isEmpty && searchTerm.nonEmpty)(
      OverlayRow(
        "No matching settings",
        segments = List(OverlaySegment("No matching settings", tone = OverlayTone.Muted))
      )
    )

  /** Whether Left/Right change `item` where it stands: an option's value, or a number's by a step. */
  private def changesInPlace(item: CommandSurfaceItem): Boolean =
    item match
      case _: CommandSurfaceItem.OptionItem => true
      case input: CommandSurfaceItem.InputItem =>
        input.kind match
          case CommandSurfaceItem.InputKind.Numeric(_) => true
          case _                                       => false
      case _ => false

  /** Renders `SettingsSurfaceState.previewRows`' capped child labels as indented, de-emphasized rows, with a trailing
    * "+N more" row when there are more children than fit. `leadingPadding` indents the row at render time
    * (`TextOverlayRenderer`); `OverlayTone.Muted` de-emphasizes it. Never selectable -- purely derived display, no new
    * state.
    */
  private[layout] def groupPreviewRows(preview: SettingsSurfaceState.PreviewRows): List[OverlayRow] =
    val labelRows   = preview.rows.map(label => previewRow(label))
    val overflowRow = Option.when(preview.overflowCount > 0)(previewRow(s"+${preview.overflowCount} more"))
    labelRows ++ overflowRow.toList

  private def previewRow(label: String): OverlayRow =
    OverlayRow(
      plainText = s"  $label",
      leadingPadding = 2,
      segments = List(OverlaySegment(label, tone = OverlayTone.Muted))
    )

  /** What Enter does on the selected Settings row, in the key hints' words, following `CommandRunnerReducer`'s
    * submit: `None` on a value row not yet typed into, where Enter does nothing.
    */
  private[layout] def settingsEnterAction(
    runner: com.serenity.command.CommandRunner,
    selectedItem: Option[CommandSurfaceItem]
  ): Option[String] =
    selectedItem match
      case Some(_: CommandSurfaceItem.GroupItem) | Some(_: CommandSurfaceItem.SettingSearchItem) => Some("open")
      case Some(_: CommandSurfaceItem.OptionItem)                                                => Some("apply")
      case Some(_: CommandSurfaceItem.ToggleItem)                                                => Some("toggle")
      case Some(_: CommandSurfaceItem.CommandItem)                                               => Some("run")
      case Some(item: CommandSurfaceItem.InputItem)
          if runner.activeSettingsSurface.exists(_.current.editingItemId.contains(item.id)) =>
        Some("save")
      case Some(item: CommandSurfaceItem.InputItem) if item.kind == CommandSurfaceItem.InputKind.Binding =>
        Some("record")
      case Some(_: CommandSurfaceItem.InputItem) | None => None

  /** What Esc does on the current Settings page: it closes at the root and cancels an edit in progress. */
  private[layout] def settingsEscapeAction(runner: com.serenity.command.CommandRunner): String =
    runner.activeSettingsSurface.map(_.current) match
      case None                          => "close"
      case Some(_: SettingsPage.Editing) => "cancel"
      case Some(_)                       => "back"

  private[layout] def commandPaletteFooter(runner: com.serenity.command.CommandRunner, itemCount: Int): String =
    val submitAction = runner.selectedItem match
      case Some(_: CommandSurfaceItem.GroupItem) | Some(_: CommandSurfaceItem.SettingSearchItem) => "open"
      case _                                                                                     => "run"
    KeyHintVocabulary.footer(Some(submitAction), "close", runner.selectedIndex + 1, itemCount)

  private[layout] def breadcrumbHeader(labels: List[String], searchTerm: Option[String]): OverlayRow =
    val safeLabels = labels.filter(_.nonEmpty) match
      case Nil      => List("submenu")
      case nonEmpty => nonEmpty
    val lastIndex = safeLabels.length - 1
    val breadcrumbSegments = safeLabels.zipWithIndex.map { (label, index) =>
      val suffix =
        if index < lastIndex then " >"
        else searchTerm.filter(_.nonEmpty).fold("")(_ => " search:")
      // Parents are muted and the current group plain; the selection colour is kept for the selected row alone.
      OverlaySegment(s"$label$suffix", tone = if index < lastIndex then OverlayTone.Muted else OverlayTone.Normal)
    }
    val segments = searchTerm.filter(_.nonEmpty) match
      case Some(term) => breadcrumbSegments :+ OverlaySegment(term)
      case None       => breadcrumbSegments
    val plainText = segments.map(_.text).mkString(" ")
    OverlayRow(
      plainText = plainText,
      cursorColumn = searchTerm.filter(_.nonEmpty).map(_ => plainText.length),
      segments = segments
    )

  // issue #931: the tab-row renderer this fed (`categoryTabs`) is retired along with the category-switcher UI
  // itself. `categoryLabel` survives -- it now only labels a search result's quiet inline category tag
  // (the trailing part of `commandRow`), not a clickable/switchable tab.
  private[layout] def categoryLabel(category: CommandCategory): String = category.label

  /** While searching, a command row names its category, since results from every category are mixed together. */
  private[layout] def searchCategory(runner: CommandRunner, command: Command): Option[CommandCategory] =
    Option.when(runner.searchTerm.nonEmpty)(command.category)

  private[layout] def commandRow(
    command: Command,
    selected: Boolean,
    shape: ListRowShape,
    category: Option[CommandCategory] = None,
    binding: Option[String],
    disabledReason: Option[String] = None
  ): OverlayRow =
    val description = disabledReason.getOrElse(command.description)
    val titleTone   = if disabledReason.isDefined then OverlayTone.Muted else OverlayTone.Normal
    val trailing    = (category.map(categoryLabel).toList ++ binding.toList).mkString("  ")
    OverlayRow.list(
      ListRowParts(
        title = OverlaySegment(command.label, tone = titleTone, fontFamily = fontFamilyForCommand(command)),
        description = Option.when(description.nonEmpty)(OverlaySegment(description, tone = OverlayTone.Muted)),
        trailing = Option.when(trailing.nonEmpty)(OverlaySegment(trailing, tone = OverlayTone.Muted))
      ),
      shape,
      selected
    )

  private def fontFamilyForCommand(command: com.serenity.command.Command): Option[String] =
    unscoped(command.intent) match
      case com.serenity.command.CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetCodeFontFamily(family))) =>
        Some(family)
      case com.serenity.command.CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextFontFamily(family))) =>
        Some(family)
      case com.serenity.command.CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetUiFontFamily(family))) =>
        Some(family)
      case _ => None

  private def unscoped(intent: com.serenity.command.CommandIntent): com.serenity.command.CommandIntent =
    intent match
      case com.serenity.command.CommandIntent.Scoped(_, inner) => unscoped(inner)
      case other                                               => other

  private[layout] def settingSearchRow(
    item: CommandSurfaceItem.SettingSearchItem,
    selected: Boolean,
    shape: ListRowShape
  ): OverlayRow =
    val trailing = (item.effectiveValue.toList :+ item.sourceScope).filter(_.nonEmpty).mkString("  ")
    OverlayRow.list(
      ListRowParts(
        title = OverlaySegment(item.label),
        description = mutedPart(item.breadcrumb.stripPrefix(SettingsRootCrumb)),
        trailing = mutedPart(trailing)
      ),
      shape,
      selected
    )

  /** A search result's path starts at the Settings root, which every result shares, so its rows leave it out. */
  private val SettingsRootCrumb = "Settings > "

  private def mutedPart(text: String): Option[OverlaySegment] =
    Option.when(text.nonEmpty)(OverlaySegment(text, tone = OverlayTone.Muted))

  /** Renders a `GroupItem` row -- shared by the palette (whose label is a breadcrumb once a search is active) and the
    * settings surface (whose label is always the plain group name).
    */
  private[layout] def groupRow(
    label: String,
    hint: Option[String],
    selected: Boolean,
    shape: ListRowShape
  ): OverlayRow =
    OverlayRow.list(ListRowParts(OverlaySegment(label), mutedPart(hint.getOrElse(""))), shape, selected)

  private[layout] def optionRow(
    option: CommandSurfaceItem.OptionItem,
    selected: Boolean,
    shape: ListRowShape
  ): OverlayRow =
    OverlayRow.list(
      ListRowParts(
        OverlaySegment(option.label),
        mutedPart(option.selectedHint.getOrElse("")),
        Option.when(option.selectedOption.nonEmpty)(OverlaySegment(option.selectedOption))
      ),
      shape,
      selected
    )

  /** Renders a `ToggleItem` (independent checkbox row) -- `checked` is passed in rather than read off `item.checked`
    * directly, mirroring how `inputRow` takes `editingText` separately from the item: the effective, possibly
    * in-place-flipped state (`CommandRunner.effectiveChecked`) lives on the runner, not baked into the item.
    */
  private[layout] def toggleRow(
    item: CommandSurfaceItem.ToggleItem,
    checked: Boolean,
    selected: Boolean,
    shape: ListRowShape
  ): OverlayRow =
    OverlayRow.list(
      ListRowParts(
        OverlaySegment(item.label),
        mutedPart(item.hint.getOrElse("")),
        Some(OverlaySegment(if checked then "On" else "Off"))
      ),
      shape,
      selected
    )

  /** Renders an `InputItem` (label, hint, and current/edited value) as a single overlay row. Shared with
    * `ContextualToolbarContentResolver`, which uses it verbatim for the toolbar's own dropdown input detail row -- both
    * resolvers need the same label/hint/value/cursor layout for an editable field, so this is that one definition
    * rather than two that could drift.
    */
  def inputRow(
    item: CommandSurfaceItem.InputItem,
    selected: Boolean,
    editingText: Option[String]
  ): OverlayRow =
    val displayText = editingText.getOrElse(item.currentValue)
    val isError     = editingText.exists(item.isOutOfBounds)
    val valueTone   = if isError then OverlayTone.Error else OverlayTone.Normal
    val cursorCol   = editingText.map(_ => s"${item.label}: ${item.hint} ".length + displayText.length)
    // issue #1056: every row with a default shows it, so "default" (the reset sentinel `parseOrDefault` accepts)
    // is discoverable without needing a changelog -- omitted for rows with no meaningful default (e.g. rich-text
    // formatting, which has no persisted "current" to reset to either, per `InputItem.defaultValue`'s own doc).
    val defaultSuffix = item.defaultValue.map(value => s" (default: $value)").getOrElse("")
    val defaultSegments =
      item.defaultValue.toList.map(value => OverlaySegment(s"(default: $value)", tone = OverlayTone.Muted))
    OverlayRow(
      plainText = s"${item.label}: ${item.hint} $displayText$defaultSuffix",
      selected = selected,
      cursorColumn = cursorCol,
      segments = List(
        OverlaySegment(item.label),
        OverlaySegment(item.hint, tone = OverlayTone.Normal),
        OverlaySegment(displayText, tone = valueTone, selected = editingText.isDefined)
      ) ++ defaultSegments,
      layout = OverlayRowLayout.Columns
    )

  /** A settings input as a list row: the explanation and default beneath the name, the value trailing, and while it is
    * edited, the text being typed as the value with the caret in it. The toolbar keeps [[inputRow]]'s columns.
    */
  private[layout] def settingsInputRow(
    item: CommandSurfaceItem.InputItem,
    selected: Boolean,
    editingText: Option[String],
    shape: ListRowShape
  ): OverlayRow =
    val value       = editingText.getOrElse(item.currentValue)
    val valueTone   = if editingText.exists(item.isOutOfBounds) then OverlayTone.Error else OverlayTone.Normal
    val explanation = (item.hint :: item.defaultValue.map(value => s"(default: $value)").toList).mkString(" ")
    val row = OverlayRow.list(
      ListRowParts(
        OverlaySegment(item.label),
        mutedPart(explanation.trim),
        Some(OverlaySegment(value, tone = valueTone))
      ),
      shape,
      selected
    )
    row.copy(cursorColumn = editingText.map(_ => row.plainText.length))
