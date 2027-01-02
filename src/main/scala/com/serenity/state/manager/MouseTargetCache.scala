package com.serenity.state.manager

import java.util.LinkedHashMap
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap}

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{InterfaceDensity, LineNumberLayout, StatusLineConfig, TextAreaInsets}
import com.serenity.lsp.config.LanguageId
import com.serenity.markdown.MarkerMode
import com.serenity.richtext.RichTextDocument
import com.serenity.rope.Rope
import com.serenity.state.models.*
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.*
import com.serenity.ui.openings.OpeningSettings
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.HeadingSettings

final private[manager] case class RopeIdentity private (value: Rope):

  override def equals(obj: Any): Boolean =
    obj match
      case that: RopeIdentity => (value: AnyRef) eq (that.value: AnyRef)
      case _                  => false

  override def hashCode(): Int =
    System.identityHashCode(value: AnyRef)

private[manager] object RopeIdentity:
  def apply(value: Rope): RopeIdentity =
    new RopeIdentity(value)

/** A surface's identity and presentation, plus only the content fields that actually feed its
  * [[com.serenity.ui.layout.LayoutEngine]] geometry (frame size/position). Command-palette surfaces carry a
  * `CommandRunner` that changes on every keystroke (search text, selection, edit state) without affecting layout, so
  * comparing full [[SurfaceContent]] equality here would defeat scene caching for the most input-heavy overlay in the
  * app. Every other surface kind keeps its full content, since several of them (context menus, comment lens, directory
  * listings, etc.) do size themselves from content.
  */
final private[manager] case class SurfaceGeometryKey(
    id: SurfaceId,
    presentation: SurfacePresentation,
    contentKey: Any
)

private[manager] object SurfaceGeometryKey:

  def from(surface: UiSurface): SurfaceGeometryKey =
    val contentKey: Any = surface.content match
      case SurfaceContent.CommandPalette(runner) =>
        // The runner's own palette is laid out from the surface's presence alone, so its search text stays out of the
        // key (#932). Settings fits what it lists, so its height follows how many items that is.
        runner.surface match
          case _: com.serenity.command.CommandRunnerSurface.Settings =>
            ("command-palette-settings", runner.settingsSurfaceItems.size)
          case _ => "command-palette"
      case SurfaceContent.StartPage(_) =>
        // LayoutEngine.calculateFloatingSurfaceHeight/Width for StartPage never read the page's content: height
        // is unconditionally maxHeight and width is content-independent. Without this, the page's selectedIndex
        // (which changes on every arrow-key press) would defeat this cache on the very next mouse-hit-testing
        // call, forcing a full LayoutEngine.calculateLayoutWithUI rebuild -- the same class of bug #932 fixed for
        // the command palette's search text, but for the startup screen's own navigation.
        "start-page"
      case other =>
        other
    SurfaceGeometryKey(surface.id, surface.presentation, contentKey)

final private[manager] case class MouseTargetLayoutKey(
    viewportSize: ViewportSize,
    fontConfig: FontConfig,
    showLineNumbers: Boolean,
    wordWrapEnabled: Boolean,
    // Column-based document layout (issue #1338): these feed `AuthoritativeUiScene.forState`'s column-aware viewport
    // narrowing and `fromBufferColumn` snapshot, so a live column-mode toggle (or a wrap-column/gap change) must
    // invalidate the cached scene -- without them a toggle re-uses the full-width scene and has no visible effect.
    columnModeEnabled: Boolean,
    columnGap: Int,
    // Count-driven columns (issue #1338, Phase 2 / slice 4): `resolvedColumnCount` reads this too, so a live change
    // to the explicit column count (with target width/gap unchanged) must also invalidate the cached scene.
    columnCount: Option[Int],
    minimumPaneWidth: Int,
    textAreaInsets: TextAreaInsets,
    wrapCells: Option[Int],
    interfaceDensity: InterfaceDensity,
    uiElementGap: Double,
    // The docked corner style reaches layout only as this margin, which also depends on the surface and the gap.
    chromeInset: Int,
    showPaneHeaders: Boolean,
    statusLine: StatusLineConfig,
    scrollbarShown: Boolean,
    tabStripShown: Boolean,
    commandRunnerVisibleRows: Int,
    commandRunnerItemGapRows: Double,
    commandRunnerCursorGapRows: Double,
    layoutState: Layout,
    focus: Focus,
    focusPaneId: Option[PaneId],
    orderedPaneIds: List[PaneId],
    paneBuffers: List[(PaneId, Option[BufferId])],
    paneSnapshotInputs: List[
      (
        PaneId,
        Option[(RopeIdentity, Viewport, TypographyRole, Option[LanguageId], Option[RichTextDocument])]
      )
    ],
    // Hidden Markdown markers change how a line wraps and where its carets sit, and which lines are revealed follows the
    // caret, so neither the text nor the viewport alone says what a pane's snapshot looks like.
    inlineMarkdown: List[(PaneId, MarkerMode, Vector[Range.Inclusive])],
    uiSurfaces: List[SurfaceGeometryKey],
    // The blocking modal layer (#814) lives outside `uiSurfaces`, so without it here two states that differ only in
    // which dialog is open share a scene key -- reopening a dialog after dismissing one returns the first's cached
    // scene, whose node references the now-gone surface id, and the renderer paints an empty frame (blank screen).
    modalStack: List[ModalDialog],
    derivedStatusLineSurface: Option[UiSurface],
    pinnedPanels: List[(SurfaceId, PanelPosition, Int)],
    lineNumberContent: List[(BufferId, RopeIdentity)],
    // Heading sizes set a heading row's height and its alignment its offset; the config reference alone is not a field
    // of the key, so without this a heading change would be served the old scene.
    headings: HeadingSettings,
    // Like `headings`, each of these reaches layout through `persisted.config` without being a field of the key.
    dropCapsEnabled: Boolean,
    // The room beside a drop cap's glyph moves every row that wraps beside it. The glyph's colour only repaints, so it
    // is not part of the key.
    dropCapGapEm: Float,
    lineNumberLayout: LineNumberLayout,
    // Per pane, since a buffer can override the configured indentation; a tab's width sets where a row wraps.
    paneTabSizes: List[(PaneId, Option[Int])],
    // Per pane, like the tab size: a buffer can override the configured openings, and while they are off nothing else
    // about them reaches layout (`OpeningSettings.layoutForm`).
    paneOpenings: List[(PaneId, Option[OpeningSettings])]
)

private[manager] object MouseTargetLayoutKey:

  final private[manager] case class Sized(state: AppState, viewportSize: ViewportSize)

  /** The key as a derived value (#1852), recomputed only when a state field [[compute]] reads is a different reference.
    * Every field it reads belongs in `references`: one left out serves a stale key, and a stale key serves a stale
    * scene (#932, #814). The viewport is compared by value in [[MouseTargetLayoutKeyCache]] instead, because callers
    * build a fresh `ViewportSize` per call.
    */
  private[manager] val derived: DerivedValue[Sized, Sized, MouseTargetLayoutKey] =
    DerivedValue(
      inputs = identity,
      references = readFields,
      compute = sized => compute(sized.state, sized.viewportSize)
    )

  private def readFields(sized: Sized): List[AnyRef] =
    val persisted = sized.state.persisted
    val runtime   = sized.state.runtime
    List(
      persisted.config,
      persisted.layout,
      persisted.focus,
      persisted.buffers,
      runtime.uiSurfaces,
      runtime.modalStack,
      // Read by `effectiveUiElementGap`, and by the status line text through `editingContext`.
      runtime.capabilities,
      // `compute` reads `state.chrome`, which is the config overlaid with these. `chrome` is a lazy val rebuilt per state,
      // so it cannot stand in as a reference.
      runtime.summons,
      // `pinnedPanels` sizes docked panels from the state's own viewport, not the one passed in.
      runtime.viewportSize,
      // `floatingStatusLineSurface` is hidden while typing.
      runtime.typingActivity
    )

  private def inlineMarkdownOf(state: AppState): List[(PaneId, MarkerMode, Vector[Range.Inclusive])] =
    state.persisted.layout.orderedPaneIds.flatMap { paneId =>
      for
        buffer <- state.persisted.layout.editorPanes
          .get(paneId)
          .flatMap(_.bufferId)
          .flatMap(state.persisted.buffers.get)
        mode = MarkerMode.of(
          state.persisted.config.inlineMarkdownViewMode,
          buffer.document.language,
          state.runtime.capabilities.isCellGrid,
          state.persisted.config.documentConfig.markdownLiveInTerminal
        )
        if mode != MarkerMode.Off
      yield (paneId, mode, if mode == MarkerMode.Live then RichTextContext.revealedLines(buffer) else Vector.empty)
    }

  private[manager] def compute(state: AppState, viewportSize: ViewportSize): MouseTargetLayoutKey =
    MouseTargetLayoutKey(
      viewportSize = viewportSize,
      fontConfig = state.persisted.config.editorConfig.fontConfig,
      showLineNumbers = state.chrome.lineNumbers,
      wordWrapEnabled = state.persisted.config.surfaceConfig.wordWrapEnabled,
      columnModeEnabled = state.persisted.config.surfaceConfig.columnModeEnabled,
      columnGap = state.persisted.config.surfaceConfig.columnGap,
      columnCount = state.persisted.config.surfaceConfig.columnCount,
      minimumPaneWidth = state.persisted.config.editorConfig.minimumPaneWidth,
      textAreaInsets = state.persisted.config.surfaceConfig.textAreaInsets,
      wrapCells = ProseColumn.wrapCells(state),
      interfaceDensity = state.persisted.config.interfaceDensity,
      uiElementGap = state.effectiveUiElementGap,
      chromeInset = ChromeFrame.inset(state),
      showPaneHeaders = state.chrome.paneHeaders,
      statusLine = state.chrome.statusLine,
      scrollbarShown = state.chrome.scrollbar,
      tabStripShown = state.showsTabStrip,
      commandRunnerVisibleRows = state.persisted.config.effectiveCommandRunnerVisibleRows,
      commandRunnerItemGapRows = state.persisted.config.effectiveCommandRunnerItemGapRows,
      commandRunnerCursorGapRows = state.effectiveCommandRunnerCursorGapRows,
      layoutState = state.persisted.layout,
      focus = state.persisted.focus,
      focusPaneId = state.persisted.focus match
        case Focus.EditorPane(paneId) if state.persisted.layout.editorPanes.contains(paneId) => Some(paneId)
        case _                                                                               => None,
      orderedPaneIds = state.persisted.layout.orderedPaneIds,
      paneBuffers = state.persisted.layout.orderedPaneIds.map(paneId =>
        paneId -> state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId)
      ),
      paneSnapshotInputs = state.persisted.layout.orderedPaneIds.map { paneId =>
        paneId -> state.persisted.layout.editorPanes
          .get(paneId)
          .flatMap(_.bufferId)
          .flatMap(state.persisted.buffers.get)
          .map(buffer =>
            (
              RopeIdentity(buffer.document.content),
              buffer.viewport,
              buffer.typographyRole,
              buffer.document.language,
              buffer.richText.richTextDocument
            )
          )
      },
      inlineMarkdown = inlineMarkdownOf(state),
      uiSurfaces = state.runtime.uiSurfaces.map(SurfaceGeometryKey.from),
      modalStack = state.runtime.modalStack,
      derivedStatusLineSurface = state.floatingStatusLineSurface,
      pinnedPanels = state.persisted.layout.workspaceTree.toList.flatMap { tree =>
        tree.dockedSurfaceIds.flatMap { id =>
          for
            position <- tree.positionForSurface(id)
            size     <- tree.currentSize(id, ChromeFrame.panelViewportSize(state))
          yield (id, position, size)
        }
      },
      lineNumberContent =
        if state.chrome.lineNumbers then
          state.persisted.buffers.toList
            .sortBy(_._1.value)
            .map((bufferId, buffer) => bufferId -> RopeIdentity(buffer.document.content))
        else Nil,
      headings = state.layoutHeadingSettings,
      dropCapsEnabled = state.persisted.config.documentConfig.dropCapsEnabled,
      dropCapGapEm = state.persisted.config.documentConfig.dropCapGapEm,
      lineNumberLayout = state.persisted.config.surfaceConfig.lineNumberLayout.normalized,
      paneTabSizes = state.persisted.layout.orderedPaneIds.map { paneId =>
        paneId -> state.persisted.layout.editorPanes
          .get(paneId)
          .flatMap(_.bufferId)
          .flatMap(state.persisted.buffers.get)
          .map(_.effectiveIndentation(state.persisted.config.indentation).tabSize)
      },
      paneOpenings = state.persisted.layout.orderedPaneIds.map { paneId =>
        paneId -> state.persisted.layout.editorPanes
          .get(paneId)
          .flatMap(_.bufferId)
          .flatMap(state.persisted.buffers.get)
          .map(_.effectiveOpenings(state.persisted.config.openingsConfig).layoutForm)
      }
    )

/** Instance-scoped (issue #1677) single-slot memo of the last [[MouseTargetLayoutKey]] computed, held as a
  * [[MouseTargetLayoutKey.derived]] memo for the viewport it was computed at. One instance lives on each
  * [[AuthoritativeUiScene]] -- itself one per render-owning entity -- rather than the JVM-wide singleton this used to
  * be a field of `object MouseTargetLayoutKey` itself, so two independently constructed scenes never share or contend
  * on this memo slot. `from` is called synchronously from mouse-hit-testing (`ContextualToolbarHitTesting`,
  * `CommandRunnerMouseHitTesting`, `MouseHitTestGeometry`, `PinnedPanelMouseHitTesting`, `EditorContextMenuHitTesting`,
  * via `AuthoritativeUiScene.layoutKeyFor`) and from the renderer's own scene preparation
  * (`AuthoritativeUiScene.forState` below) -- none of these run inside an IO fiber, so a `Ref[IO, ...]` here would need
  * forcing via `unsafeRunSync` right back into a synchronous `def` at every call site, hiding a plain compare-and-set
  * behind an effect type nothing here ever suspends on. This is the same reasoning already applied to
  * [[com.serenity.ui.renderer.RendererFrameState.BoundedRefCache]] (#1431/#1434) and to `ThemeManager`'s highlight/lex
  * caches (#1412/#1431/#1434): `AtomicReference` gives the same lock-free CAS semantics those modules settled on,
  * without threading `IO` through the entire mouse-targeting/rendering call graph.
  */
final private[manager] class MouseTargetLayoutKeyCache:

  private val lastComputation =
    new java.util.concurrent.atomic.AtomicReference[Option[(ViewportSize, Memo[MouseTargetLayoutKey])]](None)

  def from(state: AppState, viewportSize: ViewportSize): MouseTargetLayoutKey =
    val previous = lastComputation.get().collect { case (size, memo) if size == viewportSize => memo }
    val memo     = MouseTargetLayoutKey.derived.refreshed(previous, MouseTargetLayoutKey.Sized(state, viewportSize))
    if !previous.exists(_ eq memo) then lastComputation.set(Some(viewportSize -> memo))
    memo.value

/** The single owner of the prepared scene shared by rendering and mouse targeting.
  *
  * Instance-scoped (issue #1677): one instance is created per render-owning entity (held on [[RenderCaches]], threaded
  * explicitly to every render entry point and mouse-hit-testing call site) rather than a JVM-wide singleton object. Two
  * independently constructed instances share no cache state and never contend on the same lock, so two `StateManager`s
  * can render and hit-test concurrently in one JVM without one's prepared scenes leaking into, or being evicted by, the
  * other's.
  */
final private[serenity] class AuthoritativeUiScene(
    val wrappedLines: WrappedLineCache,
    buildScene: UiSceneBuilder.Build,
    counting: ScrollCounting = ScrollCounting.Inline
):
  import AuthoritativeUiScene.{FrameInputs, SceneFontKey, SceneKey}

  private val layoutKeyCache = new MouseTargetLayoutKeyCache

  /** Instance-scoped (issue #1677): delegates to this scene's own [[MouseTargetLayoutKeyCache]] rather than the
    * JVM-wide memo `object MouseTargetLayoutKey` used to hold, so callers that need a layout key without a full scene
    * (mouse-hit-testing) share the exact memo [[forState]] below populates, scoped to this owner.
    */
  def layoutKeyFor(state: AppState, viewportSize: ViewportSize): MouseTargetLayoutKey =
    layoutKeyCache.from(state, viewportSize)

  /** Bounded access-order cache of the published scenes. The monitor on it guards only a `get` or a `put`: a scene is
    * built outside it, so a lookup never waits on a build, and each scene is immutable once published. Callers are
    * synchronous (render entry points and mouse hit-testing run outside any IO fiber), so this stays a plain map rather
    * than a `Ref[IO, ...]`, as in [[com.serenity.ui.renderer.RendererFrameState.BoundedRefCache]].
    *
    * 64 is a conservative round number, not a measured bound: it covers every geometry/font/cell-metrics combination a
    * single window session realistically cycles through. Raise it if eviction churn shows up as avoidable rebuilds.
    */
  private val prepared = new LinkedHashMap[SceneKey, UiSceneSnapshot](16, 0.75f, true):
    override def removeEldestEntry(
      eldest: java.util.Map.Entry[SceneKey, UiSceneSnapshot]
    ): Boolean =
      size() > 64

  private val inFlight = new ConcurrentHashMap[SceneKey, CompletableFuture[Option[UiSceneSnapshot]]]()

  /** What the latest frame laid its scene out with: a scene laid out ahead must have the key a frame will look up. */
  private val lastFrame = new java.util.concurrent.atomic.AtomicReference[Option[FrameInputs]](None)

  /** `cellMetrics` is the "pixel" unit this scene's cell-based (non-measured) `TextLayoutSnapshot`s are built in --
    * `None` (every caller but the render entry points below) keeps this scene's long-standing behaviour of re-deriving
    * it from `codeFont`/each buffer's own font. A caller with its own notion of what a pixel means here -- `Renderer`,
    * rendering for a surface that measures no text (TUI's `TerminalRenderSurface`, where a pixel is defined to be
    * exactly one terminal cell) -- passes that explicitly instead, so the snapshot this scene hands back for painting
    * (and for mouse hit-testing, which shares it) is expressed in the same unit the caller's cursor-positioning math
    * actually uses. `Some` here also forces `TextLayoutSnapshot`'s cell (non-measured) layout path unconditionally:
    * such a caller has no font rendering to measure with at all (#1105), so the font's own measured-vs-cell
    * auto-detection -- which can trip on a "monospaced" font's own rendering-stack quirks, independent of whether the
    * caller can draw a measured run -- must not override it (#1215).
    */
  def forState(
    state: AppState,
    viewportSize: ViewportSize,
    codeFont: FontSpec,
    textFont: FontSpec,
    cellMetrics: Option[CellMetrics] = None
  ): UiSceneSnapshot =
    lastFrame.set(Some(FrameInputs(viewportSize, codeFont, textFont, cellMetrics)))
    sceneFor(state, viewportSize, codeFont, textFont, cellMetrics)

  /** Lays out, off the frame, the scene a frame drawn as the latest one was would be handed for `state`, and publishes
    * it under its own key; nothing before a frame has been drawn. Unlike [[forState]] it tells the scroll counting
    * nothing and leaves the layout-key memo alone, so a state no frame goes on to show changes nothing a frame shows.
    */
  def prepareAhead(state: AppState): Option[SceneAhead] =
    lastFrame.get.map { frame =>
      val key =
        sceneKey(
          state,
          MouseTargetLayoutKey.compute(state, frame.viewportSize),
          frame.codeFont,
          frame.textFont,
          frame.cellMetrics
        )
      val scene = publishedScene(key).getOrElse(
        buildOnce(
          key,
          () => buildScene(state, frame.viewportSize, frame.codeFont, frame.textFont, frame.cellMetrics)
        )
      )
      SceneAhead(state, scene, frame.viewportSize, frame.codeFont, frame.textFont)
    }

  private def sceneKey(
    state: AppState,
    layout: MouseTargetLayoutKey,
    codeFont: FontSpec,
    textFont: FontSpec,
    cellMetrics: Option[CellMetrics]
  ): SceneKey =
    val paneFonts = state.persisted.layout.orderedPaneIds.flatMap { paneId =>
      state.persisted.layout.editorPanes
        .get(paneId)
        .flatMap(_.bufferId)
        .flatMap(state.persisted.buffers.get)
        .map { buffer =>
          val font = if buffer.usesTextFont then textFont else codeFont
          paneId -> SceneFontKey(font.family, font.bold, font.italic, font.sizePt)
        }
    }
    SceneKey(layout, paneFonts, cellMetrics)

  private def sceneFor(
    state: AppState,
    viewportSize: ViewportSize,
    codeFont: FontSpec,
    textFont: FontSpec,
    cellMetrics: Option[CellMetrics]
  ): UiSceneSnapshot =
    val key = sceneKey(state, layoutKeyFor(state, viewportSize), codeFont, textFont, cellMetrics)
    settled(
      state.persisted.layout.activeEditorPaneId,
      publishedScene(key)
        .map(countedSince(key, _))
        .getOrElse(buildOnce(key, () => buildScene(state, viewportSize, codeFont, textFont, cellMetrics)))
    )

  /** Tells the counting what the scene just handed out shows, a cached scene as much as a new one: a bar still waiting
    * has its count, a counted one ends any count that was waiting on another size. The focused pane's count is handed
    * in first, so with more panes than count threads it is the one that starts.
    */
  private def settled(focused: Option[PaneId], scene: UiSceneSnapshot): UiSceneSnapshot =
    scene.scrollKeys.toList.sortBy((paneId, _) => !focused.contains(paneId)).foreach { (paneId, key) =>
      scene.pendingScrolls.get(paneId) match
        case Some(pending) => counting.count(paneId, pending.rows, key)
        case None          => scene.paneScrolls.get(paneId).foreach(counting.counted(paneId, _, key))
    }
    counting.keepOnly(scene.scrollKeys.keySet)
    scene

  /** A scene published while a pane's lines were still being measured gains that pane's bar once they all are. */
  private def countedSince(key: SceneKey, scene: UiSceneSnapshot): UiSceneSnapshot =
    if scene.pendingScrolls.isEmpty then scene
    else
      val counted = scene.pendingScrolls.flatMap((paneId, pending) => pending.counted.map(paneId -> _))
      if counted.isEmpty then scene
      else
        publish(
          key,
          scene
            .withPaneScrolls(scene.paneScrolls ++ counted)
            .withPendingScrolls(scene.pendingScrolls -- counted.keys)
        )

  private def publishedScene(key: SceneKey): Option[UiSceneSnapshot] =
    prepared.synchronized(Option(prepared.get(key)))

  /** One caller per key builds, outside every lock; a concurrent caller for the same key waits for that result rather
    * than laying the state out a second time, and a caller for any other key is never held up. A build that failed
    * publishes nothing, so the next caller builds afresh.
    */
  private def buildOnce(key: SceneKey, build: () => UiSceneSnapshot): UiSceneSnapshot =
    val outcome = new CompletableFuture[Option[UiSceneSnapshot]]()
    Option(inFlight.putIfAbsent(key, outcome)) match
      case Some(running) => running.join().getOrElse(buildOnce(key, build))
      case None =>
        try
          val scene = publishedScene(key).getOrElse(publish(key, build()))
          val _     = outcome.complete(Some(scene))
          scene
        finally
          val _ = outcome.complete(None)
          inFlight.remove(key, outcome): Unit

  private def publish(key: SceneKey, scene: UiSceneSnapshot): UiSceneSnapshot =
    val _ = prepared.synchronized(prepared.put(key, scene))
    scene

  /** The convenience entry point every mouse-hit-testing call site actually uses (`MouseTargetCache.fromState`,
    * `ContextualToolbarHitTesting`, `CommandRunnerMouseHitTesting`, `MouseHitTestGeometry`,
    * `PinnedPanelMouseHitTesting`, `EditorContextMenuHitTesting`). In TUI mode this must build the same cell-grid scene
    * `Renderer`'s TUI paint path builds (`CellMetrics.cellUnit`, matching `TuiRuntime`'s `CellMetricsOne`) -- otherwise
    * wrap geometry is measured from an AWT font pixel metric TUI mode never actually renders with, and a click into
    * wrapped prose lands on the wrong character (#1215-class mismatch).
    */
  def forState(state: AppState, viewportSize: ViewportSize): UiSceneSnapshot =
    sceneFor(
      state,
      viewportSize,
      FontLoader.previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Code),
      FontLoader.previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Prose),
      cellMetrics = Option.when(state.runtime.capabilities.isCellGrid)(CellMetrics.cellUnit)
    )

private[serenity] object AuthoritativeUiScene:

  final private case class SceneFontKey(family: String, bold: Boolean, italic: Boolean, size: Float)

  final private case class FrameInputs(
      viewportSize: ViewportSize,
      codeFont: FontSpec,
      textFont: FontSpec,
      cellMetrics: Option[CellMetrics]
  )

  final private case class SceneKey(
      layout: MouseTargetLayoutKey,
      paneFonts: List[(PaneId, SceneFontKey)],
      cellMetrics: Option[CellMetrics]
  )

  def apply(
    wrappedLines: WrappedLineCache = WrappedLineCache.bounded(),
    decorateBuild: UiSceneBuilder.Build => UiSceneBuilder.Build = identity,
    scrollCounting: ScrollCounting = ScrollCounting.Inline
  ): AuthoritativeUiScene =
    new AuthoritativeUiScene(wrappedLines, decorateBuild(UiSceneBuilder(wrappedLines, scrollCounting)), scrollCounting)

/** `cellMetrics` is the grid `scene` is laid out on. It is worked out once per layout key, which holds the font and the
  * frontend's grid it depends on, rather than once per pointer event.
  */
final private[manager] case class MouseTargetCache(
    layoutKey: MouseTargetLayoutKey,
    scene: UiSceneSnapshot,
    cellMetrics: CellMetrics
)

private[manager] object MouseTargetCache:

  def fromState(
    state: AppState,
    viewportSize: ViewportSize,
    authoritativeScene: AuthoritativeUiScene
  ): MouseTargetCache =
    val layoutKey = authoritativeScene.layoutKeyFor(state, viewportSize)
    val scene     = authoritativeScene.forState(state, viewportSize)
    MouseTargetCache(layoutKey, scene, MouseHitTestGeometry.sceneCellMetrics(state))
