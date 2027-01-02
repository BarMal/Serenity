package com.serenity.ui.renderer

import cats.Monoid
import cats.syntax.all.*
import com.serenity.state.models.*
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*

/** What a frame redraws, moves and keeps, per pane and of its chrome, and the screen rects it changed (`None`: all). */
final case class FramePlan(
    dirtyRowsByPane: Map[PaneId, Set[Int]],
    chrome: ChromeRepaint,
    blits: List[PixelBlit],
    preserved: List[PixelRect],
    repaintRegion: Option[List[PixelRect]],
    keptPanels: Set[SurfaceId] = Set.empty,
    keptBands: List[PixelRect] = Nil,
    rowInk: Map[PaneId, PaneRowInk] = Map.empty,
    repaintedChrome: List[PixelRect] = Nil,
    inkModes: Map[PaneId, RowInkMode] = Map.empty,
    columnRails: FrameColumnRails = FrameColumnRails.empty,
    counterBands: FrameCounterBands = FrameCounterBands.empty,
    keptEdges: Map[SurfaceId, KeptEdges] = Map.empty
)

/** Decides what a frame actually has to (re)draw and paints the resulting layer stack: the row-level reuse plan
  * ([[planFrame]]/[[dirtyRowsFor]]), which panels the frame keeps ([[panelDirtyCheck]]), and the top-level per-frame
  * orchestration ([[renderFrame]]/[[paintFrameLayers]]) that ties them together. The seam between "what changed" (fed
  * by [[RendererFrameState]]) and "what to paint" (the feature-specific renderers in the rest of this package).
  *
  * It owns the policy for whether a panel is repainted or left as the frame's pixels hold it, since that decision
  * depends on frame-wide damage the panel renderer never sees; [[RendererFloatingPanels]] paints each panel through
  * [[PanelPainting.paint]] with the outcome.
  */
object RendererFramePlanner:

  private val ChromeLayerId         = LayerId("chrome")
  private val EditorContentLayerId  = LayerId("editor-content")
  private val PinnedPanelsLayerId   = LayerId("pinned-panels")
  private val FloatingPanelsLayerId = LayerId("floating-panels")
  private val ModalLayerId          = LayerId("modal")

  /** Draws the frame of `state`, over what `surface` keeps of the last one where `damage` allows.
    *
    * `lifted` names floating panels to leave out because something else shows them, as an animation does: the page is
    * drawn as if they were not there, and [[RendererFloatingPanels.renderLifted]] paints one by itself. The frame that
    * starts or stops leaving a panel out must name it in `damage`.
    */
  def renderFrame(
    state: AppState,
    cursorVisible: Boolean,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    scene: UiSceneSnapshot,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    output: Option[FrameOutput],
    damage: Damage,
    caches: com.serenity.state.manager.RenderCaches = com.serenity.state.manager.RenderCaches.create(),
    lifted: Set[SurfaceId] = Set.empty
  ): Option[EditorPaneRenderPlan] =
    surface.hideCursor()

    val editorRenderPlan = state.startPageSurface.flatMap { startPage =>
      startPage.content match
        case SurfaceContent.StartPage(page) => Some(page -> startPage.id)
        case _                              => None
    } match
      case Some((page, startPageId)) =>
        surface.clearViewport(state.persisted.theme.background)
        forgetPreservedContent(surface, output, caches)
        FrameCounting.planned(caches.frameCounters, None, viewportSize, cellMetrics)
        RendererStartPage.renderPage(
          page,
          state.persisted.config.interfaceConfig.startPage,
          surface,
          viewportSize,
          state.persisted.theme,
          uiFont,
          cellMetrics,
          uiMetrics,
          Option.when(surface.text.measuresText)(caches.measurer).flatten,
          // Its keys go to whatever holds the keyboard, so the page names them only while that is the page itself.
          showHints = state.persisted.focus == Focus.Surface(startPageId)
        )
        val floatContext =
          RenderContext(
            surface,
            scene.calculatedLayout,
            cursorVisible,
            cursorColor,
            codeFont,
            textFont,
            uiFont,
            cellMetrics,
            uiMetrics,
            caches = caches,
            lifted = lifted
          )
        val panels = FramePanels.of(state, floatContext, scene)
        RendererFloatingPanels.renderFloatingPanels(state, floatContext, panels)
        // This branch never reaches `paintFrameLayers`, so paint the modal layer here or a blocking modal opened from
        // the startup page (the open-file dialog) would be invisible (#1289).
        RendererFloatingPanels.renderModalLayer(state, floatContext, scene, panels)
        None
      case None =>
        val prepared = caches.frameState
          .preparedSceneFor(surface)
          .filter(_.matches(scene, codeFont, textFont, uiFont, cellMetrics, uiMetrics, viewportSize))
          .getOrElse {
            val next = prepareScene(
              state,
              surface,
              viewportSize,
              scene,
              cursorVisible,
              cursorColor,
              codeFont,
              textFont,
              uiFont,
              cellMetrics,
              uiMetrics,
              caches
            )
            caches.frameState.rememberPreparedScene(surface, next)
            next
          }
        val finalizedScene = prepared.scene
        val context = RenderContext(
          surface,
          finalizedScene.calculatedLayout,
          cursorVisible,
          cursorColor,
          codeFont,
          textFont,
          uiFont,
          cellMetrics,
          uiMetrics,
          caches,
          Some(viewportSize),
          lifted
        )
        // The prepared scene is reused while the layout is, which says nothing of the annotations drawn on it.
        val editorRenderPlan = prepared.renderPlan.copy(
          annotations = RendererPaneSetup.annotationsFor(
            state,
            context,
            prepared.renderPlan.snapshots,
            prepared.renderPlan.columnSnapshots
          )
        )
        val fieldHadCaret = caches.frameState.fieldCaret.isDefined
        val panels        = FramePanels.of(state, context, finalizedScene)
        val scrollbars    = RendererScrollbars.visualsFor(state, context, editorRenderPlan, panels)
        // The caret passes between the document and a field inside one panel, which reports only that panel's damage.
        val caretMoved  = fieldHadCaret != caches.frameState.fieldCaret.isDefined
        val frameDamage = if caretMoved then damage |+| documentCarets(state) else damage
        val framePlan =
          planFrame(state, context, editorRenderPlan, viewportSize, output, frameDamage, panels, scrollbars)
        // Recorded *after* `planFrame` (and thus `dirtyRowsFor`) has read this surface's snapshots for this frame, so
        // this frame's own snapshots become "previous" only for the frame after it -- see
        // `previousSnapshots`' doc comment.
        caches.frameState.rememberSnapshots(surface, editorRenderPlan.recordSnapshots)
        caches.frameState.screenSnapshots.remember(output, editorRenderPlan.recordSnapshots)
        framePlan match
          case Some(plan) if plan.preserved.nonEmpty =>
            RendererScrollReuse.clearKeeping(surface, state.persisted.theme.background, plan)
          case _ =>
            surface.clearViewport(state.persisted.theme.background)
        val framePanels = framePlan.fold(panels)(plan => panels.keeping(plan.keptPanels, plan.keptEdges))
        paintFrameLayers(state, context, editorRenderPlan, finalizedScene, framePlan, frameDamage, framePanels)
        RendererScrollbars.paintTerminal(state, context, editorRenderPlan, panels)
        commitFramePlan(framePlan, output)
        FrameCounting.planned(caches.frameCounters, framePlan, viewportSize, cellMetrics)
        Some(editorRenderPlan.copy(thumbs = RendererScrollbars.thumbs(scrollbars)))

    caches.framePhases.flush(surface.flush())
    FrameCounting.flushed(caches.frameCounters, surface)
    editorRenderPlan

  private def documentCarets(state: AppState): Damage =
    val shown = state.persisted.layout.editorPanes.values.flatMap(_.bufferId).toList.distinct
    Monoid[Damage].combineAll(shown.flatMap(state.persisted.buffers.get).flatMap(Damage.caretsIn))

  /** Paint one frame's editor content as an explicit, z-ordered stack of layers rather than a hard-coded sequence of
    * calls -- the compositing seam #1100 introduces. Every layer paints directly into the shared `context.surface`
    * (none has a buffer of its own), so [[LayerCompositor.orderedForComposite]] resolving to the paint order is all
    * there is to it.
    */
  private def paintFrameLayers(
    state: AppState,
    context: RenderContext,
    editorRenderPlan: EditorPaneRenderPlan,
    scene: UiSceneSnapshot,
    framePlan: Option[FramePlan],
    damage: Damage,
    panels: FramePanels
  ): Unit =
    val modalDamage = currentModalDamage(state, damage)
    val layers = List(
      Layer(ChromeLayerId, zOrder = 0, LayerEffect.identity, damage),
      Layer(EditorContentLayerId, zOrder = 1, LayerEffect.identity, damage),
      Layer(PinnedPanelsLayerId, zOrder = 2, LayerEffect.identity, damage),
      Layer(FloatingPanelsLayerId, zOrder = 3, LayerEffect.identity, damage),
      Layer(ModalLayerId, zOrder = 4, LayerEffect.identity, modalDamage)
    )
    PanelPainting.forgetStale(state, panels, context.surface, context.caches)
    val chrome     = framePlan.map(_.chrome).getOrElse(ChromeRepaint.Whole)
    val rails      = framePlan.fold(FrameColumnRails.of(context, editorRenderPlan))(_.columnRails)
    val counters   = framePlan.fold(FrameCounterBands.of(state, context, editorRenderPlan))(_.counterBands)
    val keptOff    = PreservedPixels.of(context, framePlan)
    val dirtyByRow = keptOff.rowsToPaint(framePlan.map(_.dirtyRowsByPane).getOrElse(Map.empty))
    val paintByLayer: Map[LayerId, () => Unit] = Map(
      ChromeLayerId -> { () =>
        if chrome.paintsAny then
          keptOff(RendererChromePlan.paint(state, context, editorRenderPlan, chrome, rails, counters))
      },
      EditorContentLayerId -> { () =>
        val spills = RowSpillPass.owner(context, framePlan).map(_ -> PaintedRowSpills())
        keptOff {
          RendererPaneContent.renderEditorPanes(state, context, editorRenderPlan, dirtyByRow, chrome, spills.map(_._2))
          RendererChapterGhosts.render(state, context, editorRenderPlan, dirtyByRow, spills.map(_._2))
          RendererCursorReadout.render(state, context, editorRenderPlan, dirtyByRow)
        }
        spills.foreach { (owner, painted) =>
          framePlan.foreach(plan => RowSpillPass.repair(state, context, editorRenderPlan, plan, keptOff, painted))
          RowSpillPass.remember(context, owner, editorRenderPlan, painted, framePlan.fold(Map.empty)(_.inkModes))
        }
      },
      PinnedPanelsLayerId   -> { () => RendererFloatingPanels.renderPinnedPanels(state, context, scene, panels) },
      FloatingPanelsLayerId -> { () => RendererFloatingPanels.renderFloatingPanels(state, context, panels) },
      ModalLayerId -> { () =>
        RendererFloatingPanels.renderModalLayer(state, context, scene, panels, framePlan.fold(Nil)(_.preserved))
      }
    )
    LayerCompositor.orderedForComposite(layers).foreach(layer => paintByLayer(layer.id)())

  /** Whether the modal layer needs repainting this frame -- `Damage.Nothing` means it doesn't, matching
    * `renderModalLayer`'s own `scene.modalBackdrop.foreach` no-op. `runtime.modalStack` (#814) can hold more than one
    * dialog (a confirmation opened on top of another), so this checks every dialog currently open rather than assuming
    * at most one -- any one of them being named by `damage` (or `damage` being `Everything`) makes the whole layer
    * dirty, since `renderModalLayer` repaints the entire stack together, not dialog-by-dialog.
    */
  private def currentModalDamage(state: AppState, damage: Damage): Damage =
    state.runtime.modalStack
      .map(dialog => Damage.narrowToSurface(damage, dialog.id))
      .find(_ != Damage.Nothing)
      .getOrElse(Damage.Nothing)

  /** Whether a pinned/expanded/floating panel identified by `surfaceId` must repaint this frame rather than be left as
    * the frame's pixels hold it.
    *
    * `Damage.narrowToSurface(damage, surfaceId)` is `Damage.Nothing` whenever this frame's damage doesn't name this
    * surface, even if it names something else entirely (editor content elsewhere, chrome, another surface). That is
    * safe because a panel, like the modal, never reads pixels back off the frame it paints onto: it only redraws when
    * its own `Damage.Surface` entry says so.
    */
  def panelDirtyCheck(damage: Damage)(surfaceId: SurfaceId): Boolean =
    Damage.narrowToSurface(damage, surfaceId) != Damage.Nothing

  /** Drop every reuse promise attached to this surface and force the next repaint to cover the whole canvas.
    *
    * Used by frames that repaint the canvas from scratch (the start page) or that stand `planFrame`'s optimisation down
    * entirely, where no pane row survives -- the accumulated damage this identity was tracking is now moot, since
    * everything just got redrawn from nothing this surface's own bookkeeping remembers.
    */
  def forgetPreservedContent(
    surface: RenderSurface,
    output: Option[FrameOutput],
    caches: com.serenity.state.manager.RenderCaches
  ): Unit =
    surface.persistentContentKey.foreach { key =>
      caches.frameState.forgetBufferState(key)
      // The previous frame's snapshots and panel rects are reuse promises about pixels this surface no longer holds,
      // so they go with the rest of them. `preparedScenes` stays: it is a layout memo, not a promise about pixels, and
      // its own `matches` check is what decides whether it still applies.
      caches.frameState.forgetPreviousFrameState(key)
      caches.frameState.paintedPanels.forget(key)
    }
    output.foreach { value =>
      caches.frameState.forgetScreenState(value.screenToken)
      value.reset()
    }

  private def commitFramePlan(framePlan: Option[FramePlan], output: Option[FrameOutput]): Unit =
    output.foreach(_.commit(framePlan))

  /** Decide which pane rows this frame still has to draw, and which pixel bands it may keep from an earlier frame.
    *
    * Returns `None` — meaning "draw everything, remember nothing" — whenever the frame cannot be reasoned about safely:
    * a surface that does not preserve pixels. A floating/pinned/modal/expanded layer being visible no longer stands the
    * whole optimisation down by itself (`#1000`, retiring the old `overlaysMayCoverPanes` check) --
    * `DamageProducer.fullRenderDamage` reports `Everything` whenever `uiSurfaces`/`focus` actually change, which still
    * wipes out any stale shadow/blur/translucency bleed the instant an overlay appears, moves, resizes or changes
    * content, while leaving row reuse active on every other frame an overlay merely sits on screen. `damage` is always
    * folded into every tracked identity first, regardless of which branch this frame takes, so a pixel buffer that sits
    * idle through a stood-down frame does not lose the damage that frame reported.
    */
  private def planFrame(
    state: AppState,
    context: RenderContext,
    renderPlan: EditorPaneRenderPlan,
    viewportSize: ViewportSize,
    output: Option[FrameOutput],
    damage: Damage,
    panels: FramePanels,
    scrollbars: Map[PaneId, ScrollbarVisual]
  ): Option[FramePlan] =
    context.caches.frameState.accumulateBufferDamage(output, damage)
    context.caches.frameState.accumulateScreenDamage(output, damage)

    val plan = context.surface.persistentContentKey
      .map { persistenceKey =>
        val panes    = RendererPaneSetup.paneRecordsFor(state, context, renderPlan)
        val rails    = FrameColumnRails.of(context, renderPlan)
        val counters = FrameCounterBands.of(state, context, renderPlan)
        val paneIds  = panes.keySet
        val allPanesReusable =
          renderPlan.paneLayouts.keySet.forall(panes.contains) &&
            state.persisted.layout.orderedPaneIds.forall(panes.contains)

        val bufferDamageSinceLastDraw = context.caches.frameState.drainBufferDamage(output, persistenceKey)
        val inputsOrPanesChanged =
          context.caches.frameState.drawStateChanged(
            persistenceKey,
            paneIds,
            RendererFrameState.renderInputsFor(context, viewportSize)
          )
        val geometryChanged =
          context.caches.frameState.chromeGeometryChanged(persistenceKey, ChromeGeometry.of(renderPlan))
        val effectiveDamage =
          if inputsOrPanesChanged || geometryChanged then Damage.Everything
          else DialogRepaint.withDialogs(state, bufferDamageSinceLastDraw)

        // A ghost is derived from a note's text and from which chapters are empty, and the readout from where the caret
        // rests, none of which a buffer's own damage reports. Rows whose overlay changed are found by comparing frames
        // below; the screen's repaint region has no such comparison, so it is withheld from panes showing either.
        val previousGhosts = context.caches.frameState.previousRowGhostsFor(persistenceKey)
        val ghostPaneIds = panes.filter { (paneId, record) =>
          RendererChapterGhosts.paneShowsGhosts(state, record.bufferId) || RowOverlays.hasReadout(record.rowOverlays) ||
          previousGhosts.get(paneId).exists(RowOverlays.hasReadout)
        }.keySet
        val movable =
          RendererScrollReuse.rowsMayMove(state, context, renderPlan, persistenceKey, effectiveDamage, geometryChanged)
        val widened               = !PreservedPixels.clipsKeptPixels(context.surface)
        val chromeRegions         = RendererChromePlan.regions(context, renderPlan, panes)
        def moves(paneId: PaneId) = movable && renderPlan.columnSnapshotsFor(paneId).isEmpty
        def dirtyFrom(cover: PanelCover, damage: Damage, paneId: PaneId, record: PaneFrameRecord) =
          damageDirtyRows(damage, record, cover, !moves(paneId), widened)
        val (cover, frameDamage) = PanelCover
          .of(state, context, persistenceKey, panels, chromeRegions.all)
          .settled(effectiveDamage, panes, previousGhosts)(dirtyFrom)
        val redraws = panes.map { (paneId, record) =>
          // Found once the rows that move are known: an overlay moved with its row's pixels is already where it shows.
          def overlayRows(previousRowOf: Int => Int) = DropCapLayout.closedOverGlyphs(
            DirtyLineDiff.dilate(
              RowOverlays
                .changedRows(previousGhosts.getOrElse(paneId, Vector.empty), record.rowOverlays, previousRowOf),
              record.rowRects.length
            ),
            record.snapshot
          )
          paneId -> RendererScrollReuse.planPane(
            state,
            context,
            renderPlan,
            paneId,
            record,
            persistenceKey,
            dirtyFrom(cover, frameDamage, paneId, record),
            moves(paneId),
            overlayRows
          )
        }
        context.caches.frameState.rememberRowGhosts(persistenceKey, panes.view.mapValues(_.rowOverlays).toMap)
        val dirtyRowsByPane = redraws.map((paneId, redraw) => paneId -> redraw.dirtyRows)
        val chrome = RendererChromePlan.plan(
          state,
          context,
          renderPlan,
          panes,
          persistenceKey,
          frameDamage,
          dirtyRowsByPane,
          geometryChanged || DialogRepaint.keepsNoChrome(state),
          redraws.collect { case (paneId, redraw) if redraw.blits.nonEmpty => paneId }.toSet,
          counters,
          chromeRegions
        )
        val keptRows = panes.toList.flatMap {
          case (paneId, record) =>
            val dirty = dirtyRowsByPane.getOrElse(paneId, record.rowRects.indices.toSet)
            val bleed = RendererChromePlan.withBleed(context)
            record.rowRects.indices.collect { case row if !dirty.contains(row) => bleed(record.rowRects(row)) }
        }
        val preserved =
          keptRows ++ RendererChromePlan.preservedRects(state, context, renderPlan, panes, chrome, rails, counters)
        RowSpillPass.carryAlongMovedRows(context, persistenceKey, panes, dirtyRowsByPane)
        val inkModes = RowSpillPass.inkModesOf(context, persistenceKey, panes, dirtyRowsByPane)
        // Only a kept row whose ink reaches past its band is painted beside repainted chrome; a pane painted whole
        // keeps no row.
        val repaintedChrome =
          if !inkModes.values.exists(_ == RowInkMode.Reaching) then Nil
          else RowSpillPass.repaintedChrome(context, renderPlan, panes, chrome, preserved)
        val keptBands =
          keptRows ++ RendererChromePlan.guardedGutterBands(state, context, renderPlan, panes, chrome, counters)

        val rowInk = RowSpillPass.inkOf(
          context,
          persistenceKey,
          panes.filter((paneId, _) => !inkModes.get(paneId).contains(RowInkMode.AllDirty))
        )

        val blits = redraws.values.flatMap(_.blits).toList
        val keptPanels =
          if Damage.isEverything(effectiveDamage) || blits.nonEmpty || !PanelPainting.canKeep(context) ||
              state.runtime.modalStack.nonEmpty
          then Set.empty[SurfaceId]
          else
            val repainted =
              panes.toList
                .flatMap { (paneId, record) =>
                  dirtyRowsByPane.getOrElse(paneId, record.rowRects.indices.toSet).toList.flatMap(record.rowRects.lift)
                }
                .map(RendererChromePlan.withBleed(context)) ++
                RowSpillPass.paintedChrome(context, renderPlan, panes, chrome, preserved)(region =>
                  panels.sites.valuesIterator.exists(_.painted.intersects(region))
                )
            val frame =
              PanelReuse.Frame(context.surface.viewportWidth, context.surface.viewportHeight, context.cursorVisible)
            PanelReuse.kept(
              panels,
              PanelPainting.holds(context, persistenceKey, frame),
              panelDirtyCheck(damage),
              repainted,
              context.caches.frameState.previousFloatingSurfaceRectsFor(persistenceKey)
            )

        // The screen shows the previous frame, while the pixels this surface preserves come from the one before that,
        // so the repaint region is measured against damage accumulated since the screen was last published to, and
        // only when every pane is reusable and the published pane set hasn't shifted underneath it.
        val screenDamageSincePublish = context.caches.frameState.drainScreenDamage(output)
        val screenSnapshots          = context.caches.frameState.screenSnapshots.shownOn(output)
        val screenScrollbars         = context.caches.frameState.scrollbarsChangedOnScreen(output, scrollbars)
        val screenVacated = context.caches.frameState.bandsVacatedOnScreen(
          output,
          panes.flatMap((paneId, record) => PixelRect.unionOf(record.rowRects).map(paneId -> _))
        )
        val screenPanels = context.caches.frameState.screenPanels.exchange(output, panels.sites)
        val boundedRepaintEligible =
          !context.caches.frameState.screenPaneIdsChanged(output, paneIds) && allPanesReusable && !geometryChanged &&
            ghostPaneIds.isEmpty && screenPanels.bounds(screenDamageSincePublish)
        val repaintRegion =
          Option.when(boundedRepaintEligible) {
            RendererRepaintRegion.rects(
              context,
              renderPlan,
              panes,
              screenDamageSincePublish,
              dirtyRowsFor(screenDamageSincePublish, _, _, screenSnapshots, widened),
              RendererScrollbars.strips(context, renderPlan, screenScrollbars) ++ screenVacated ++
                screenPanels.rects(screenDamageSincePublish),
              rails
            )
          }

        FramePlan(
          dirtyRowsByPane = dirtyRowsByPane,
          chrome = chrome,
          blits = blits,
          preserved = preserved ++ keptPanels.toList.flatMap(panels.sites.get).map(_.painted),
          keptBands = keptBands,
          repaintRegion = repaintRegion,
          keptPanels = keptPanels,
          rowInk = rowInk,
          repaintedChrome = repaintedChrome,
          inkModes = inkModes,
          columnRails = rails,
          counterBands = counters,
          keptEdges = PanelEdges.keptBy(cover.steady, panels, state, context)
        )
      }

    if plan.isEmpty then forgetPreservedContent(context.surface, output, context.caches)
    plan

  /** Rows of `record` that `damage` marks dirty, translated from buffer line numbers to this pane's current visual row
    * indices -- every row of a damaged line, but only the rows a [[Damage.BufferCells]] span falls on
    * ([[rowsUnderSpans]]) -- widened by one row on each side and by the rows whose glyphs reach outside the band this
    * pane can preserve. `Damage.Everything` dirties every row, since it carries no per-buffer detail to translate. The
    * rows a panel uncovers are not among them: a panel is published as its own rects ([[ScreenPanels]]).
    *
    * Unioned with [[DirtyLineDiff.dirtyRows]] comparing this pane's [[TextLayoutSnapshot]] as the screen last showed it
    * (`screenSnapshots`, from [[ScreenSnapshots.shownOn]]) against `record.snapshot`: `Damage`'s buffer-line facts only
    * ever name the paragraph actually edited, so a paragraph whose own content is untouched but whose *screen row*
    * moved -- because an earlier paragraph's edit changed how many rows it wraps into -- is otherwise never marked
    * dirty, leaving stale pixels from the row's old frame in place. `TextVisualLine` carries no cursor/selection state,
    * so this catches reflow shifts precisely without making the `Damage`-based half above redundant: a selection- or
    * cursor-only change can leave every row's `TextVisualLine` equal while still needing a redraw, which only `Damage`
    * reports.
    */
  private def dirtyRowsFor(
    damage: Damage,
    paneId: PaneId,
    record: PaneFrameRecord,
    screenSnapshots: Map[PaneId, TextLayoutSnapshot],
    widened: Boolean
  ): Set[Int] =
    damageDirtyRows(damage, record, PanelCover.none, scrollIsEveryRow = true, widened) ++
      DirtyLineDiff.dirtyRows(screenSnapshots.get(paneId), record.snapshot)

  /** The rows `damage` itself marks dirty -- [[dirtyRowsFor]] without the comparison of snapshots. A scroll
    * ([[Damage.BufferScrolled]]) marks every row unless the caller goes on to find where the rows moved to
    * (`scrollIsEveryRow` false), as the frame being painted does and the screen's repaint region cannot.
    *
    * The rows a panel `damage` names no longer hides ([[PanelCover]]) are dirty too: `Damage.Surface` says which
    * surface changed, not which pane pixels it used to cover, and a kept row there would keep the panel's pixels.
    */
  private def damageDirtyRows(
    damage: Damage,
    record: PaneFrameRecord,
    cover: PanelCover,
    scrollIsEveryRow: Boolean,
    widened: Boolean
  ): Set[Int] =
    val facts    = Damage.rowFactsFor(record.bufferId, damage)
    val everyRow = facts.everyRow && (scrollIsEveryRow || !facts.scrollOnly)
    if everyRow || Damage.isEverything(damage) then record.rowBufferLines.indices.toSet
    else
      def isDirtyLine(line: Int): Boolean = facts.lines.contains(line) || facts.fromLine.exists(_ <= line)
      val lineRows =
        if facts.lines.isEmpty && facts.fromLine.isEmpty then Set.empty
        else record.rowBufferLines.indices.filter(row => isDirtyLine(record.rowBufferLines(row))).toSet
      val dirty = lineRows ++ rowsUnderSpans(record, facts.spans)
      DropCapLayout.closedOverGlyphs(
        (if widened then DirtyLineDiff.dilate(dirty, record.rowBufferLines.length) else dirty) ++
          record.overflowingRows ++
          cover.uncoveredRows(damage, record.rowRects),
        record.snapshot
      )

  /** The visual rows each span's columns fall on. A column at a wrap boundary matches both rows it sits between, as the
    * caret lookup does. A span that matches no row of its line (whitespace dropped at a wrap, say) dirties the whole
    * line rather than nothing.
    */
  private def rowsUnderSpans(record: PaneFrameRecord, spans: List[Damage.BufferCells]): Set[Int] =
    spans.toSet.flatMap { span =>
      val lineRows =
        record.snapshot.visualLines.zipWithIndex.filter((visualLine, _) => visualLine.bufferLine == span.row)
      val touched = lineRows.collect {
        case (visualLine, row)
            if span.fromColumn <= visualLine.endColumn && span.toColumn.forall(_ > visualLine.startColumn) =>
          row
      }
      if touched.nonEmpty then touched else lineRows.map(_._2)
    }

  def prepareScene(
    state: AppState,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    scene: UiSceneSnapshot,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    caches: com.serenity.state.manager.RenderCaches = com.serenity.state.manager.RenderCaches.create()
  ): PreparedScene =
    val context = RenderContext(
      surface,
      scene.calculatedLayout,
      cursorVisible,
      cursorColor,
      codeFont,
      textFont,
      uiFont,
      cellMetrics,
      uiMetrics,
      caches = caches
    )
    val renderPlan = RendererPaneSetup.prepareEditorPaneRenderPlan(state, context, scene)
    PreparedScene(
      scene,
      renderPlan,
      codeFont,
      textFont,
      uiFont,
      cellMetrics,
      uiMetrics,
      viewportSize
    )
