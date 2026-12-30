package com.serenity.ui.presets

import java.text.Normalizer
import java.util.Locale

import com.serenity.config.*
import com.serenity.session.SessionLayout
import com.serenity.session.given
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.layout.given
import com.serenity.ui.theme.Theme
import io.circe.*
import io.circe.generic.semiauto.deriveEncoder
import io.circe.syntax.*

final case class UiPreset(
    name: String,
    config: AppConfig,
    themeName: Option[String] = None,
    dockedPanels: List[SessionDockedPanel] = Nil,
    targetEditorPaneCount: Option[Int] = None,
    workspaceTree: Option[SessionWorkspaceNode] = None,
    maximizedWorkspaceNodeId: Option[String] = None,
    // Some(true) enters full screen when applied and Some(false) leaves it; none leaves the window as it is (#1999).
    fullScreen: Option[Boolean] = None,
    schemaVersion: Int = UiPreset.CurrentSchemaVersion,
    unknownFields: JsonObject = JsonObject.empty,
    configUnknownFields: JsonObject = JsonObject.empty
):

  /** This preset naming `theme` -- none when blank, as the codec reads a blank name -- or no theme at all. */
  def withThemeName(theme: Option[String]): UiPreset =
    copy(themeName = theme.map(_.trim).filter(_.nonEmpty))

  /** Flat view of the persisted panel content, independent of workspace-tree topology. */
  def pinnedPanels: List[SessionPinnedPanel] = dockedPanels.map(_.panel)

  /** This preset with its docked panels moved onto their fixed surface ids (see [[SessionDockedPanel.withPanelIds]]).
    */
  def withPanelIds: UiPreset =
    val (panels, tree) = SessionDockedPanel.withPanelIds(dockedPanels, workspaceTree)
    copy(dockedPanels = panels, workspaceTree = tree)

object UiPreset:

  /** Schema version 2 adds workspace trees, docked panel snapshots, and maximised-node identity -- the same shape
    * session persistence uses (see [[com.serenity.session.SessionState.CurrentSchemaVersion]]). Version-1 presets
    * decode through the legacy `pinnedPanels` field, migrated into `dockedPanels` with synthesised surface identity and
    * no persisted tree; applying such a preset falls back to the same legacy topology session restore uses. Invalid
    * version-2 trees fall back the same way, preserving buffers and supported panel content.
    */
  val CurrentSchemaVersion: Int = 2

  def normalizedName(name: String): String =
    Normalizer.normalize(name.trim, Normalizer.Form.NFC)

  def nameKey(name: String): String =
    normalizedName(name).toLowerCase(Locale.ROOT)

  export BuiltInUiPresets.{builtIns, builtInNames, builtIn}

  enum Patch:
    case Appearance(config: AppConfig, themeName: Option[String] = None)
    case DocumentDefaults(config: AppConfig)
    case LanguageTools(config: AppConfig)
    case TextDisplay(config: AppConfig)
    case Typography(config: AppConfig)

    def applyTo(preset: UiPreset): UiPreset =
      this match
        case Appearance(config, themeName) =>
          preset.copy(
            config = patchAppearanceConfig(preset.config, config),
            themeName = themeName.orElse(preset.themeName)
          )
        case DocumentDefaults(config) =>
          preset.copy(config = patchDocumentDefaultsConfig(preset.config, config))
        case LanguageTools(config) =>
          preset.copy(config = patchLanguageToolsConfig(preset.config, config))
        case TextDisplay(config) =>
          preset.copy(config = patchTextDisplayConfig(preset.config, config))
        case Typography(config) =>
          preset.copy(config = patchTypographyConfig(preset.config, config))

  private def patchAppearanceConfig(base: AppConfig, source: AppConfig): AppConfig =
    base
      .withInterfaceConfig(source.interfaceConfig)
      .withCursorConfig(source.cursorConfig)

  private def patchDocumentDefaultsConfig(base: AppConfig, source: AppConfig): AppConfig =
    base.withDocumentConfig(source.documentConfig)

  private def patchLanguageToolsConfig(base: AppConfig, source: AppConfig): AppConfig =
    base.withLanguageToolsConfig(source.languageToolsConfig)

  private def patchTextDisplayConfig(base: AppConfig, source: AppConfig): AppConfig =
    base
      .withStatusLine(source.statusLine)
      .withSurfaceConfig(
        base.surfaceConfig.copy(
          showLineNumbers = source.surfaceConfig.showLineNumbers,
          wordWrapEnabled = source.surfaceConfig.wordWrapEnabled,
          textAreaInsets = source.surfaceConfig.textAreaInsets,
          wrapColumn = source.surfaceConfig.wrapColumn
        )
      )

  private def patchTypographyConfig(base: AppConfig, source: AppConfig): AppConfig =
    base.withEditorConfig(base.editorConfig.copy(fontConfig = source.editorConfig.fontConfig))

  private def patchWorkflowChrome(
    base: AppConfig,
    source: AppConfig,
    includeWordWrap: Boolean = false,
    includeContextualToolbar: Boolean = false,
    includeTextAreaInsets: Boolean = false
  ): AppConfig =
    base
      .withStatusLine(source.statusLine)
      .withSurfaceConfig(
        base.surfaceConfig.copy(
          showLineNumbers = source.surfaceConfig.showLineNumbers,
          showPaneHeaders = source.surfaceConfig.showPaneHeaders,
          wordWrapEnabled =
            if includeWordWrap then source.surfaceConfig.wordWrapEnabled else base.surfaceConfig.wordWrapEnabled,
          contextualToolbarEnabled =
            if includeContextualToolbar then source.surfaceConfig.contextualToolbarEnabled
            else base.surfaceConfig.contextualToolbarEnabled,
          textAreaInsets =
            if includeTextAreaInsets then source.surfaceConfig.textAreaInsets else base.surfaceConfig.textAreaInsets,
          wrapColumn = if includeTextAreaInsets then source.surfaceConfig.wrapColumn else base.surfaceConfig.wrapColumn
        )
      )

  /** The writing aids a prose workflow turns on, keeping the rest of the user's spell-check setup. */
  private def patchProseWriting(base: AppConfig, source: AppConfig): AppConfig =
    base
      .withSmartPunctuation(source.languageToolsConfig.smartPunctuationEnabled)
      .withSpellCheck(base.languageToolsConfig.spellCheck.copy(enabled = source.languageToolsConfig.spellCheck.enabled))
      .withTypewriterScrolling(source.surfaceConfig.typewriterScrollingEnabled)
      .withFocusedTextBody(source.surfaceConfig.focusedTextBodyEnabled)

  /** A built-in workflow is one of [[builtInNames]], matched by name. */
  private[presets] def isBuiltInWorkflow(preset: UiPreset): Boolean =
    builtInNames.exists(name => nameKey(name) == nameKey(preset.name))

  /** Exposed at `presets` visibility so [[UiPresetDiff]] can reuse this exact resolution rather than reimplementing it
    * -- the "would apply" side of a built-in workflow's diff has to be the same merge `applyBuiltInWorkflowToState`
    * actually performs.
    */
  private[presets] def mergeBuiltInWorkflowConfig(base: AppConfig, preset: UiPreset): AppConfig =
    val source = preset.config
    // The workflow's app mode travels with it: a prose workflow on a code workspace would otherwise leave the
    // settings tree filtering out exactly the prose groups the workflow just made relevant.
    // Whether the readout shows travels with the workflow too; how long the caret rests before it does stays the
    // person's own.
    val withMode       = base.withAppMode(source.appMode).withReadoutEnabled(source.interfaceConfig.readout.enabled)
    val withTypography = patchTypographyConfig(withMode, source)

    nameKey(preset.name) match
      case "writing" =>
        val withChrome = patchWorkflowChrome(withTypography, source, includeTextAreaInsets = true)
        patchProseWriting(withChrome, source)
          .withDocumentConfig(source.documentConfig)
          .withInterfaceConfig(withMode.interfaceConfig.copy(density = source.interfaceDensity))
      case "documentation" =>
        patchWorkflowChrome(withTypography, source)
          .withDocumentConfig(source.documentConfig)
      case "code" =>
        patchWorkflowChrome(withTypography, source)
          .withInterfaceConfig(withMode.interfaceConfig.copy(density = source.interfaceDensity))
          .withSyntaxHighlighting(source.languageToolsConfig.syntaxHighlightingEnabled)
          .withSpellCheck(base.languageToolsConfig.spellCheck.copy(enabled = false))
      case "compact" =>
        patchWorkflowChrome(
          withTypography,
          source,
          includeWordWrap = true,
          includeContextualToolbar = true
        )
          .withInterfaceConfig(withMode.interfaceConfig.copy(density = source.interfaceDensity))
          .withSyntaxHighlighting(source.languageToolsConfig.syntaxHighlightingEnabled)
          .withSpellCheck(base.languageToolsConfig.spellCheck.copy(enabled = false))
      case "review" =>
        patchWorkflowChrome(withTypography, source)
          .withInterfaceConfig(withMode.interfaceConfig.copy(density = source.interfaceDensity))
      case _ => base

  private def unknownJsonFields(raw: JsonObject, known: JsonObject): JsonObject =
    JsonObject.fromIterable(
      raw.toIterable.flatMap {
        case (key, rawValue) =>
          known(key) match
            case None => Some(key -> rawValue)
            case Some(knownValue) =>
              (rawValue.asObject, knownValue.asObject) match
                case (Some(rawObject), Some(knownObject)) =>
                  val nestedUnknown = unknownJsonFields(rawObject, knownObject)
                  Option.when(nestedUnknown.nonEmpty)(key -> Json.fromJsonObject(nestedUnknown))
                case _ => None
      }
    )

  /** `config` is what the preset holds, where known: the preset's own edit pages show it rather than the live one. */
  final case class Preview(name: String, hint: String, config: Option[AppConfig] = None)

  object Preview:

    def fromPreset(preset: UiPreset): Preview =
      Preview(preset.name, UiPresetSummary.previewHint(preset), Some(preset.config))

    def fromName(name: String): Preview =
      Preview(name.trim, "Saved workspace setup")

  def capture(
    name: String,
    state: AppState,
    preferredWindowSize: Option[com.serenity.config.PreferredWindowSize],
    fullScreen: Boolean = false
  ): UiPreset =
    val normalizedName = name.trim
    val dockedPanels   = SessionDockedPanel.captureFrom(state)
    val workspaceTree  = SessionWorkspaceNode.captureFrom(state, dockedPanels)
    UiPreset(
      name = normalizedName,
      config = state.persisted.config.withWindowConfig(
        state.persisted.config.windowConfig.copy(
          preferredSize = preferredWindowSize.orElse(state.persisted.config.preferredWindowSize)
        )
      ),
      themeName = Some(state.persisted.theme.name),
      dockedPanels = dockedPanels,
      targetEditorPaneCount = Option(state.persisted.layout.editorPanes.size).filter(_ > 0),
      workspaceTree = workspaceTree,
      maximizedWorkspaceNodeId = SessionWorkspaceNode.captureMaximizedNodeId(state, workspaceTree),
      fullScreen = Option.when(fullScreen)(true)
    )

  def applyToState(preset: UiPreset, state: AppState, presetTheme: Option[Theme]): AppState =
    applyToState(
      preset.withPanelIds,
      state,
      appliedTheme(state.persisted.config, state.persisted.theme, presetTheme),
      appliedConfig(state.persisted.config, preset)
    )

  /** The theme `running` ends up with after a preset that carries `presetTheme` (none when the preset names no theme)
    * is applied. While `running` follows the OS the OS-chosen theme stays: the preset's theme is neither applied nor
    * written into the light, dark or high-contrast slot -- those slots are the person's own mapping, kept like the rest
    * of `theme.*` (see [[appliedConfig]]), and a preset is not the place to rewrite it.
    */
  private[presets] def appliedTheme(running: AppConfig, current: Theme, presetTheme: Option[Theme]): Theme =
    if running.themeFollowConfig.followSystem then current else presetTheme.getOrElse(current)

  /** `preset`'s config as it takes over from `running`: hotkeys read the way `running` holds its own, and the
    * `theme.follow_system` settings stay as `running` has them -- whether the theme tracks the OS is not part of how a
    * workspace looks, so a preset (captured with it off, or on someone else's machine) neither switches it off nor on.
    */
  private[presets] def appliedConfig(running: AppConfig, preset: UiPreset): AppConfig =
    HotkeyOverrides
      .likeRunning(running, preset.config)
      .withThemeFollowConfig(running.themeFollowConfig)
      .withHeadingsConfig(running.headingsConfig)

  /** Apply a built-in workflow without replacing unrelated persisted configuration -- the theme included: a workflow is
    * about how the workspace behaves, and the user's colours are theirs (#1880).
    */
  def applyBuiltInWorkflowToState(preset: UiPreset, state: AppState): AppState =
    applyToState(
      preset.withPanelIds,
      state,
      state.persisted.theme,
      mergeBuiltInWorkflowConfig(state.persisted.config, preset)
    )

  private def applyToState(preset: UiPreset, state: AppState, theme: Theme, config: AppConfig): AppState =
    val unpinnedSurfaces = state.runtime.uiSurfaces.filter {
      _.presentation match
        case SurfacePresentation.Docked => false
        case _                          => true
    }
    // The old docked panels are wholly replaced by `preset.dockedPanels` below -- prune them from the tree here
    // (issue #817: the sole record of docked placement) rather than leaving stale entries for a later pass to notice.
    val prunedIds = state.pinnedSurfaces.map(_.id).toSet
    val prunedTree = prunedIds.foldLeft(state.persisted.layout.workspaceTree) { (tree, id) =>
      tree.flatMap(_.removeSurface(id)).orElse(tree)
    }

    val withoutPinnedFocus =
      state.persisted.focus match
        case Focus.Surface(surfaceId) if state.pinnedSurfaces.exists(_.id == surfaceId) =>
          state.persisted.layout.activeEditorPaneId.map(Focus.EditorPane.apply).getOrElse(state.persisted.focus)
        case _ =>
          state.persisted.focus

    // Panels restore keyed by their own persisted surface id (not freshly allocated) so identity matches whatever
    // the persisted workspace tree's docked-surface nodes reference.
    val restoredPanels        = preset.dockedPanels.map(docked => docked.panel.toUiSurface(SurfaceId(docked.surfaceId)))
    val reservedNextSurfaceId = state.runtime.nextSurfaceId.reserveAtLeast(SessionLayout.nextSurfaceId(restoredPanels))

    // A preset's own persisted `workspaceTree` (issue #820) carries real nested topology, so it takes priority when
    // it still validates against the panes/panels actually being applied. Otherwise redock each panel one at a time
    // onto the existing (pruned) tree at its saved position/size, preserving whatever editor-pane split structure was
    // already there -- the same behaviour presets had before they could persist a tree of their own. Only when there
    // is no existing tree to redock onto do we fall back to rebuilding the legacy pane-strip-plus-dock topology (the
    // same last-resort session restore uses), so applying a preset never leaves an invalid layout.
    val decodedTree = preset.workspaceTree
      .flatMap(SessionWorkspaceNode.toWorkspaceNode)
      .map(WorkspaceTree.apply)
      .filter(_.validationErrors(state.persisted.layout.editorPanes.keySet, restoredPanels.map(_.id).toSet).isEmpty)

    val panelViewport = ChromeFrame.panelViewportSize(state)
    val redockedTree = preset.dockedPanels.zip(restoredPanels).foldLeft(prunedTree) {
      case (Some(tree), (docked, surface)) =>
        val (splitId, leafId) = tree.nextDockIds(surface.id)
        tree
          .dockSized(surface.id, docked.panel.position, splitId, leafId, docked.panel.size, panelViewport)
          .orElse(Some(tree))
      case (None, _) =>
        None
    }

    val fallbackTree = SessionDockedPanel.fallbackWorkspaceTree(
      state.persisted.layout.orderedPaneIds,
      preset.dockedPanels
    )

    val treeWithPanels = decodedTree.orElse(redockedTree).orElse(fallbackTree)

    val maximizedWorkspaceNodeId = preset.maximizedWorkspaceNodeId
      .map(WorkspaceNodeId.apply)
      .filter(nodeId => treeWithPanels.exists(_.surfaceIdForNode(nodeId).nonEmpty))

    val restoredState = state.copy(
      persisted = state.persisted.copy(
        config = config,
        theme = theme,
        focus = withoutPinnedFocus,
        layout = state.persisted.layout.copy(
          workspaceTree = treeWithPanels.orElse(state.persisted.layout.workspaceTree),
          maximizedWorkspaceNodeId = maximizedWorkspaceNodeId
        )
      ),
      runtime = state.runtime.copy(
        uiSurfaces = unpinnedSurfaces ++ restoredPanels,
        nextSurfaceId = reservedNextSurfaceId
      )
    )

    applyEditorPaneTarget(restoredState, preset.targetEditorPaneCount)

  private def applyEditorPaneTarget(state: AppState, targetEditorPaneCount: Option[Int]): AppState =
    targetEditorPaneCount match
      case Some(count) if count > 0 => resizeEditorPanes(state, count)
      case _                        => state

  private def resizeEditorPanes(state: AppState, targetCount: Int): AppState =
    val activePaneId = state.persisted.layout.activeEditorPaneId
      .filter(state.persisted.layout.editorPanes.contains)
      .orElse(state.persisted.layout.orderedPaneIds.find(state.persisted.layout.editorPanes.contains))
      .getOrElse(PaneId(0))
    val existingPaneIds = activePaneId :: state.persisted.layout.orderedPaneIds.filter(paneId =>
      paneId != activePaneId && state.persisted.layout.editorPanes.contains(paneId)
    )
    val existingTargetPaneIds = existingPaneIds.take(targetCount)
    val missingPaneCount      = targetCount - existingTargetPaneIds.size
    val newPaneIds =
      LazyList
        .iterate(state.runtime.nextPaneId.value)(_ + 1)
        .map(PaneId.apply)
        .filterNot(state.persisted.layout.editorPanes.contains)
        .take(missingPaneCount)
        .toList
    val targetPaneIds = existingTargetPaneIds ++ newPaneIds
    val priorityBufferIds = (state.focusedBufferId.toList ++
      state.persisted.layout.editorPanes.get(activePaneId).flatMap(_.bufferId).toList).distinct
    val visibleBufferIds = priorityBufferIds ++ state.persisted.bufferOrder.filter(bufferId =>
      state.persisted.buffers.contains(bufferId) && !priorityBufferIds.contains(bufferId)
    )
    val resizedPanes = targetPaneIds.zipWithIndex.map { (paneId, index) =>
      val basePane = state.persisted.layout.editorPanes.getOrElse(paneId, EditorPane.empty(paneId))
      paneId -> basePane.copy(id = paneId, bufferId = visibleBufferIds.lift(index))
    }.toMap
    val nextActivePaneId = targetPaneIds.headOption
    // state.runtime.nextPaneId.value is always present, so folding from it as the seed always yields the true max.
    val nextPaneId = PaneId(targetPaneIds.map(_.value + 1).foldLeft(state.runtime.nextPaneId.value)(_ max _))
    val nextFocus = state.persisted.focus match
      case Focus.EditorPane(paneId) if targetPaneIds.contains(paneId) =>
        state.persisted.focus
      case Focus.Surface(surfaceId) if state.surfaceById(surfaceId).nonEmpty =>
        state.persisted.focus
      case _ =>
        nextActivePaneId.map(Focus.EditorPane.apply).getOrElse(state.persisted.focus)

    val finalTree = WorkspaceTree.withExactPanes(state.persisted.layout.workspaceTree, targetPaneIds)

    state.copy(
      persisted = state.persisted.copy(
        layout = state.persisted.layout.copy(
          editorPanes = resizedPanes,
          activeEditorPaneId = nextActivePaneId,
          workspaceTree = finalTree
        ),
        focus = nextFocus
      ),
      runtime = state.runtime.copy(nextPaneId = nextPaneId)
    )

  private given rawUiPresetEncoder: Encoder.AsObject[UiPreset] = deriveEncoder

  given Encoder[UiPreset] = Encoder.AsObject.instance { preset =>
    val encodedConfig = Json
      .fromJsonObject(preset.configUnknownFields)
      .deepMerge(preset.config.asJson)
    val encodedPreset = rawUiPresetEncoder
      .encodeObject(preset)
      .remove("unknownFields")
      .remove("configUnknownFields")
      .filter((key, value) => !(Set("themeName", "fullScreen").contains(key) && value.isNull))
      .add("config", encodedConfig)
    preset.unknownFields.deepMerge(encodedPreset)
  }

  private val KnownFields = Set(
    "name",
    "config",
    "themeName",
    "dockedPanels",
    "pinnedPanels",
    "targetEditorPaneCount",
    "workspaceTree",
    "maximizedWorkspaceNodeId",
    "fullScreen",
    "schemaVersion"
  )

  /** Reads the current `dockedPanels` shape when present; otherwise migrates the legacy `pinnedPanels` shape (a flat
    * panel list with no stable surface identity) by synthesising one, matching schema-v1 session decode.
    */
  private def decodeDockedPanels(cursor: HCursor): Decoder.Result[List[SessionDockedPanel]] =
    cursor.downField("dockedPanels").focus match
      // A panel whose content no longer decodes (a kind since removed) is dropped, as session restore does, rather
      // than losing the whole preset.
      case Some(_) =>
        cursor.get[List[Json]]("dockedPanels").map(_.flatMap(_.as[SessionDockedPanel].toOption))
      case None =>
        cursor.getOrElse[List[Json]]("pinnedPanels")(Nil).map { legacyJson =>
          val legacyPanels = legacyJson.flatMap(_.as[SessionPinnedPanel].toOption)
          legacyPanels.zipWithIndex.map { case (panel, index) => SessionDockedPanel(s"legacy-panel-$index", panel) }
        }

  given Decoder[UiPreset] = Decoder.instance { cursor =>
    for
      name                     <- cursor.get[String]("name")
      config                   <- cursor.get[AppConfig]("config")
      themeName                <- cursor.getOrElse[Option[String]]("themeName")(None).map(_.filter(_.nonEmpty))
      dockedPanels             <- decodeDockedPanels(cursor)
      targetEditorPaneCount    <- cursor.get[Option[Int]]("targetEditorPaneCount")
      workspaceTree            <- cursor.getOrElse[Option[SessionWorkspaceNode]]("workspaceTree")(None)
      maximizedWorkspaceNodeId <- cursor.getOrElse[Option[String]]("maximizedWorkspaceNodeId")(None)
      fullScreen               <- cursor.getOrElse[Option[Boolean]]("fullScreen")(None)
      schemaVersion            <- cursor.getOrElse[Int]("schemaVersion")(1)
      _ <- Either.cond(
        schemaVersion <= CurrentSchemaVersion,
        (),
        DecodingFailure(
          s"Unsupported UI preset schema version: $schemaVersion (current: $CurrentSchemaVersion)",
          cursor.history
        )
      )
    yield
      val unknown = cursor.value.asObject.fold(JsonObject.empty)(objectValue =>
        JsonObject.fromIterable(objectValue.toIterable.filterNot((key, _) => KnownFields.contains(key)))
      )
      val configUnknownFields = cursor.downField("config").focus.flatMap(_.asObject).fold(JsonObject.empty) { rawConfig =>
        unknownJsonFields(rawConfig, config.asJson.asObject.getOrElse(JsonObject.empty))
      }
      UiPreset(
        name,
        config,
        themeName,
        dockedPanels,
        targetEditorPaneCount,
        workspaceTree,
        maximizedWorkspaceNodeId,
        fullScreen,
        schemaVersion,
        unknown,
        configUnknownFields
      )
  }
