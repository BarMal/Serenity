package com.serenity.ui.renderer

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import com.serenity.config.AppConfig
import com.serenity.state.models.*
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*

/** Identity of the screen a frame publishes to -- a newtype over the backing canvas/surface's own reference identity,
  * for the same reason [[SurfaceContentIdentity]] wraps a pixel buffer's.
  */
opaque type ScreenIdentity = AnyRef

object ScreenIdentity:
  def apply(value: AnyRef): ScreenIdentity = value

/** The render parameters that shape a frame but are not part of `AppState`, so `DamageProducer` -- which only diffs
  * `AppState` -- has no way to see them change: the window's pixel size, the three fonts, and the metrics/overrides a
  * caller derives from them. Tracked per persistence key so a mismatch against the last frame drawn with that key can
  * force a full redraw the same blunt way the retired `ChromeKey` did by including these fields directly in its own
  * structural comparison.
  */
final case class RenderInputs(
    viewportSize: ViewportSize,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor]
)

/** Per-persistence-key bookkeeping this module remembers across frames, replacing the retired `ChromeKey`/
  * `FrameRecord`/`PaneContentKey`/`PaneRowKey` reconstruct-and-diff machinery. Nothing here holds a structural snapshot
  * of a frame to diff against -- staleness is `Damage`, reported by the code that made a change, accumulated across
  * however many frames a pixel buffer or the screen sits unvisited via [[DamageAccumulator]]. What is kept is only
  * enough to know when that accumulation cannot be trusted on its own: the set of panes actually drawn (a pane can
  * appear or disappear -- e.g. an empty buffer gaining content -- without the layout reference changing, which is
  * `paneChromeDamage`'s usual signal for that), and the non-`AppState` [[RenderInputs]] above.
  */
final case class DrawState(paneIds: Set[PaneId], inputs: RenderInputs)

/** What a frame's annotations are worked out from, compared by object identity: each part is an immutable value the
  * state replaces rather than edits, so the same object is the same answer and nothing needs deep comparison.
  */
final class AnnotationInputs private (private val parts: Vector[AnyRef]):

  def sameAs(other: AnnotationInputs): Boolean =
    parts.length == other.parts.length && parts.lazyZip(other.parts).forall(_ eq _)

object AnnotationInputs:
  def apply(parts: AnyRef*): AnnotationInputs = new AnnotationInputs(parts.toVector)

/** The render-plan cache entry [[RendererFramePlanner.prepareScene]] produces and cursor-only entry points reuse when
  * nothing that would invalidate it has changed.
  */
final case class PreparedScene(
    scene: UiSceneSnapshot,
    renderPlan: EditorPaneRenderPlan,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    viewportSize: ViewportSize
):

  def matches(
    candidateScene: UiSceneSnapshot,
    candidateCodeFont: FontSpec,
    candidateTextFont: FontSpec,
    candidateUiFont: FontSpec,
    candidateCellMetrics: CellMetrics,
    candidateUiMetrics: CellMetrics,
    candidateViewportSize: ViewportSize
  ): Boolean =
    (scene eq candidateScene) &&
      codeFont == candidateCodeFont &&
      textFont == candidateTextFont &&
      uiFont == candidateUiFont &&
      cellMetrics == candidateCellMetrics &&
      uiMetrics == candidateUiMetrics &&
      viewportSize == candidateViewportSize

/** Per-frame caches consulted across the whole module: the prepared render plan a cursor-only redraw can reuse, the
  * accumulated repaint damage a persisting surface hasn't drawn yet, and the previous frame's floating-panel rects/pane
  * snapshots later frames diff against. All the module's mutable bookkeeping lives here, behind [[BoundedRefCache]], in
  * one place, regardless of which render entry point or frame-planning step reads or updates it.
  *
  * Instance-scoped (issue #1677): one instance is created per render-owning entity (one per `StateManager`, held on
  * [[com.serenity.state.manager.RenderCaches]] and threaded explicitly through every render entry point and
  * frame-planning call via [[RenderContext]]) rather than shared as a JVM-wide singleton. Two independently constructed
  * instances share no state and never contend on the same lock, so two `StateManager`s can render concurrently in one
  * JVM without one's frame state leaking into or evicting the other's.
  */
final class RendererFrameState(initialCapacity: Int):

  /** Per-cache capacity for every [[BoundedRefCache]] below, shared by all of them so [[configureCacheCapacity]]
    * retunes every cache at once. These caches are keyed by object identity (`SurfaceContentIdentity`,
    * `ScreenIdentity`, `RenderSurface`) with no notion of when their key is done being useful -- the retired
    * `WeakHashMap`s handled that by letting an entry disappear once nothing else in the app referenced its key, which
    * also kept a recycled image-pool identity or a long-lived test run's surfaces from pinning cache entries forever. A
    * `Ref`-backed `Map` cannot observe reachability the way a weak key can, so this bounds growth the other safe way
    * instead: capping each cache to its most recently *written* entries and evicting the rest. Eviction is safe (not
    * just convenient) because every reader here already treats an untracked identity exactly like one that has never
    * been seen -- `drainBufferDamage`/`drainScreenDamage` report `Damage.Everything`, `drawStateChanged`/
    * `screenPaneIdsChanged` report a change, and a cached layer image simply isn't reused. So an evicted-but-still-live
    * surface costs one extra full redraw the next time it's touched, not incorrect output. 64 (the config default, see
    * `AppConfig.surfaceConfig.rendererFrameStateCacheCapacity`) mirrors the bound
    * [[com.serenity.state.manager.AuthoritativeUiScene]]'s own `prepared` cache already uses for the same "no real
    * bound, but must not grow forever" reason, comfortably above the handful of surfaces/screens a single window (or a
    * single test) ever has live at once -- raise it if a session with many concurrently open surfaces sees avoidable
    * extra redraws from eviction churn (#1433).
    */
  private val cacheCapacity: AtomicInteger = new AtomicInteger(initialCapacity)

  /** Retunes every [[BoundedRefCache]]'s capacity at once, clamped to `AppConfig`'s configured bounds. Applied once at
    * `StateManager` construction from the loaded config, and again by `StateManagerConfigEffects` whenever
    * `render.frame_state_cache_capacity` changes, so a session picks up a tuned value both at startup and live.
    */
  def configureCacheCapacity(capacity: Int): Unit =
    cacheCapacity.set(AppConfig.clampRendererFrameStateCacheCapacity(capacity))

  /** The capacity every [[BoundedRefCache]] is currently bounded to, for diagnostics and tests. */
  def currentCacheCapacity: Int = cacheCapacity.get()

  /** Frame state below is kept per surface, keyed by the same [[SurfaceContentIdentity]] the damage accumulator uses:
    * what one surface drew last frame says nothing about what another one preserves, and a single slot shared by every
    * surface made whichever surface painted most recently the "previous frame" for all of them. A surface with no
    * persistence key preserves nothing between frames, so it has no previous frame to remember and none is kept for it
    * -- it redraws in full, which is what a non-persisting surface does anyway.
    */
  private val preparedScenes = new BoundedRefCache[SurfaceContentIdentity, PreparedScene](cacheCapacity)

  private val annotationMemos =
    new BoundedRefCache[SurfaceContentIdentity, (AnnotationInputs, Map[BufferId, BufferRenderAnnotations])](
      cacheCapacity
    )

  /** `compute`'s result for `inputs`, reused for as long as the surface's next frame is handed the very same inputs. A
    * surface that persists nothing has no frame to carry it over to, so it works them out each time.
    */
  def annotationsFor(surface: RenderSurface, inputs: AnnotationInputs)(
    compute: => Map[BufferId, BufferRenderAnnotations]
  ): Map[BufferId, BufferRenderAnnotations] =
    surface.persistentContentKey.fold(compute) { key =>
      annotationMemos
        .get(key)
        .collect { case (previous, annotations) if previous.sameAs(inputs) => annotations }
        .getOrElse {
          val annotations = compute
          annotationMemos.put(key, inputs -> annotations)
          annotations
        }
    }

  private val lineAnnotationMemos =
    new BoundedRefCache[(SurfaceContentIdentity, BufferId), (LineAnnotationsKey, LineAnnotations)](cacheCapacity)

  /** `compute`'s result for a buffer's `key`, reused while the surface's frames show the same lines of the same
    * annotations: a caret move replaces the buffer, and so misses [[annotationsFor]], without changing any of them.
    * Otherwise the last frame's are handed to `carried`, which may make them `key`'s for less than `compute` costs.
    */
  def lineAnnotationsFor(surface: RenderSurface, bufferId: BufferId, key: LineAnnotationsKey)(
    carried: (LineAnnotationsKey, LineAnnotations) => Option[LineAnnotations]
  )(compute: => LineAnnotations): LineAnnotations =
    surface.persistentContentKey.fold(compute) { surfaceKey =>
      val held = lineAnnotationMemos.get(surfaceKey -> bufferId)
      held
        .collect { case (previous, annotations) if previous.sameAs(key) => annotations }
        .getOrElse {
          val annotations = held.flatMap(carried.tupled).getOrElse(compute)
          lineAnnotationMemos.put(surfaceKey -> bufferId, key -> annotations)
          annotations
        }
    }

  def preparedSceneFor(surface: RenderSurface): Option[PreparedScene] =
    surface.persistentContentKey.flatMap(preparedScenes.get)

  def rememberPreparedScene(surface: RenderSurface, scene: PreparedScene): Unit =
    surface.persistentContentKey.foreach(key => preparedScenes.put(key, scene))

  /** Screen-pixel rects the floating panels (`renderFloatingPanels`'s `overlays`) occupied on the *previous* frame a
    * surface painted, keyed by surface id within it. `planFrame`/`dirtyRowsFor` read this before `renderFloatingPanels`
    * runs for the current frame, so it always reflects the frame before the one being planned -- exactly what's needed
    * to find the pane rows a moved/resized/closed panel vacated (see `dirtyRowsFor`'s doc comment). Updated at the end
    * of `renderFloatingPanels` once this frame's rects are known, ready for the next frame's `planFrame` call.
    */
  private val previousFloatingSurfaceRects =
    new BoundedRefCache[SurfaceContentIdentity, Map[SurfaceId, PixelRect]](cacheCapacity)

  def previousFloatingSurfaceRectsFor(key: SurfaceContentIdentity): Map[SurfaceId, PixelRect] =
    previousFloatingSurfaceRects.get(key).getOrElse(Map.empty)

  /** Spike only: every surface's panels, for a probe that holds no surface key. */
  private[serenity] def previousFloatingSurfaceRectsForSpike: Map[SurfaceId, PixelRect] =
    previousFloatingSurfaceRects.snapshot.values.flatten.toMap

  def rememberFloatingSurfaceRects(surface: RenderSurface, rects: Map[SurfaceId, PixelRect]): Unit =
    surface.persistentContentKey.foreach(key => previousFloatingSurfaceRects.put(key, rects))

  private val fieldCaretRef = new AtomicReference[Option[PixelRect]](None)

  /** The focused field's caret as of the last frame's panels, in the window's logical pixels. */
  def fieldCaret: Option[PixelRect] = fieldCaretRef.get()

  def rememberFieldCaret(caret: Option[PixelRect]): Unit = fieldCaretRef.set(caret)

  /** Each pane's [[TextLayoutSnapshot]] as of the *previous* frame planned for a surface, keyed by pane id within it --
    * `dirtyRowsFor` reads this (via `planFrame`, which always runs before this state is updated for the frame being
    * planned) to catch rows whose content shifted because an *upstream* paragraph's edit changed how many rows it wraps
    * into, not just rows whose own buffer line `Damage` names directly (see [[DirtyLineDiff]]'s doc comment). Updated
    * right after `planFrame` returns for a frame, from that same frame's `renderPlan.snapshots`, so the next frame's
    * `planFrame` call sees this frame's snapshots as "previous" -- the same before/after timing
    * [[previousFloatingSurfaceRects]] documents above, except the snapshot itself (not a later paint step) is already
    * known by the time `planFrame` runs, so there's no need to wait for painting to record it.
    */
  private val previousSnapshots =
    new BoundedRefCache[SurfaceContentIdentity, Map[PaneId, TextLayoutSnapshot]](cacheCapacity)

  def previousSnapshotsFor(key: SurfaceContentIdentity): Map[PaneId, TextLayoutSnapshot] =
    previousSnapshots.get(key).getOrElse(Map.empty)

  def rememberSnapshots(surface: RenderSurface, snapshots: Map[PaneId, TextLayoutSnapshot]): Unit =
    surface.persistentContentKey.foreach(key => previousSnapshots.put(key, snapshots))

  private[renderer] val screenSnapshots = new ScreenSnapshots(cacheCapacity)

  /** Each pane's [[PaneFrameRecord.rowOverlays]] as of the previous frame planned for a surface, to find the rows whose
    * ghost or readout changed without any buffer damage saying so.
    */
  private val previousRowGhosts =
    new BoundedRefCache[SurfaceContentIdentity, Map[PaneId, Vector[Option[RowOverlay]]]](cacheCapacity)

  def previousRowGhostsFor(key: SurfaceContentIdentity): Map[PaneId, Vector[Option[RowOverlay]]] =
    previousRowGhosts.get(key).getOrElse(Map.empty)

  def rememberRowGhosts(key: SurfaceContentIdentity, overlays: Map[PaneId, Vector[Option[RowOverlay]]]): Unit =
    previousRowGhosts.put(key, overlays)

  /** What each surface's line numbers looked like when it was last planned: a number repaints only when its look
    * changes.
    */
  private val lineNumberLooks = new BoundedRefCache[SurfaceContentIdentity, LineNumberLooks](cacheCapacity)

  def lineNumberLooksFor(key: SurfaceContentIdentity): Option[LineNumberLooks] = lineNumberLooks.get(key)

  def rememberLineNumberLooks(key: SurfaceContentIdentity, looks: LineNumberLooks): Unit =
    lineNumberLooks.put(key, looks)

  /** How far each row a surface holds spilled past its band when those pixels were painted ([[RowSpillMemory]]). */
  private val rowSpills =
    new BoundedRefCache[SurfaceContentIdentity, Map[PaneId, PaneSpills]](cacheCapacity)

  def rowSpillsFor(key: SurfaceContentIdentity): Map[PaneId, PaneSpills] =
    rowSpills.get(key).getOrElse(Map.empty)

  def rememberRowSpills(key: SurfaceContentIdentity, spills: Map[PaneId, PaneSpills]): Unit =
    rowSpills.put(key, spills)

  /** How far each row the screen shows spills past its band. A window draws its frames into images in turn, so the
    * surface a frame is drawn on may never have held ink the screen still shows (#2634).
    */
  private val screenRowSpills = new BoundedRefCache[ScreenIdentity, Map[PaneId, PaneSpills]](cacheCapacity)

  def rowSpillsShownOn(screen: ScreenIdentity): Map[PaneId, PaneSpills] =
    screenRowSpills.get(screen).getOrElse(Map.empty)

  def rememberRowSpillsShown(screen: ScreenIdentity, spills: Map[PaneId, PaneSpills]): Unit =
    screenRowSpills.put(screen, spills)

  /** What the screen last showed of each bar, to present a bar's strip when it has moved. */
  private val screenScrollbars = new BoundedRefCache[ScreenIdentity, Map[PaneId, ScrollbarVisual]](cacheCapacity)

  /** The panes whose bar in `current` differs from the one `output`'s screen last showed, which `current` then becomes;
    * every bar when there is no screen to measure against.
    */
  def scrollbarsChangedOnScreen(output: Option[FrameOutput], current: Map[PaneId, ScrollbarVisual]): Set[PaneId] =
    output.fold(current.keySet) { value =>
      screenScrollbars.modify(tracked =>
        (
          tracked.updated(value.screenToken, current),
          RendererScrollbars.changed(current, tracked.getOrElse(value.screenToken, Map.empty))
        )
      )
    }

  private val screenPaneExtents = new BoundedRefCache[ScreenIdentity, Map[PaneId, PixelRect]](cacheCapacity)

  def bandsVacatedOnScreen(output: Option[FrameOutput], current: Map[PaneId, PixelRect]): List[PixelRect] =
    output.fold(Nil)(value => screenPaneExtents.modify(ScreenPaneExtents.exchange(value.screenToken, current)))

  /** Drops `key`'s remembered previous-frame snapshots and floating-panel rects -- used by
    * [[RendererFramePlanner.forgetPreservedContent]] when a surface's preserved pixels are no longer valid, since both
    * are reuse promises about pixels that surface no longer holds.
    */
  def forgetPreviousFrameState(key: SurfaceContentIdentity): Unit =
    previousSnapshots.remove(key)
    previousRowGhosts.remove(key)
    lineNumberLooks.remove(key)
    rowSpills.remove(key)
    previousFloatingSurfaceRects.remove(key)

  private val bufferDamage    = new BoundedRefCache[SurfaceContentIdentity, Damage](cacheCapacity)
  private val bufferDrawState = new BoundedRefCache[SurfaceContentIdentity, DrawState](cacheCapacity)

  private val chromeGeometries = new BoundedRefCache[SurfaceContentIdentity, ChromeGeometry](cacheCapacity)

  /** Records `geometry` as the rects `key`'s chrome was last painted into and reports whether it differs -- chrome the
    * surface kept from that frame is only where it should be while the rects have not moved. `Damage` cannot say so: a
    * line-number column widening as the document passes 99 lines changes no layout reference.
    */
  def chromeGeometryChanged(key: SurfaceContentIdentity, geometry: ChromeGeometry): Boolean =
    chromeGeometries.modify(tracked => (tracked.updated(key, geometry), !tracked.get(key).contains(geometry)))

  /** Which screen each tracked buffer identity was last drawn for, so [[accumulateBufferDamage]] only folds a frame's
    * damage into buffers that actually belong to the same screen -- e.g. the same `SwingWindow`'s own two pooled
    * images. Without this, every buffer identity ever tracked shares one process-wide map with no notion of which ones
    * are actually part of the same image pool: harmless in production (there is only ever one real window, so "every
    * tracked identity" and "every identity in this window's pool" are the same set), but any other concurrently running
    * render session -- another window, or another independent `render` call in the same process -- would otherwise have
    * its damage silently mixed into this one's, and vice versa.
    */
  private val bufferScreen = new BoundedRefCache[SurfaceContentIdentity, ScreenIdentity](cacheCapacity)

  /** Distinct from [[bufferDamage]] because base images alternate: the pixels a surface preserves come from two frames
    * ago, while the screen shows the last one published.
    */
  private val screenDamage  = new BoundedRefCache[ScreenIdentity, Damage](cacheCapacity)
  private val screenPaneIds = new BoundedRefCache[ScreenIdentity, Set[PaneId]](cacheCapacity)

  val paintedPanels = new PaintedPanelRecords(cacheCapacity)

  /** Drops every buffer-scoped cache entry for `key` -- used by [[RendererFramePlanner.forgetPreservedContent]]
    * alongside [[forgetPreviousFrameState]] when a surface's preserved pixels are no longer valid.
    */
  def forgetBufferState(key: SurfaceContentIdentity): Unit =
    bufferDamage.remove(key)
    bufferScreen.remove(key)
    bufferDrawState.remove(key)
    chromeGeometries.remove(key)

  /** Drops every screen-scoped cache entry for `screenToken`, the [[forgetBufferState]] counterpart for the screen
    * rather than a preserving surface.
    */
  def forgetScreenState(screenToken: ScreenIdentity): Unit =
    screenDamage.remove(screenToken)
    screenPaneIds.remove(screenToken)
    screenScrollbars.remove(screenToken)
    screenRowSpills.remove(screenToken)
    screenSnapshots.forget(screenToken)

  /** Folds `damage` into every buffer identity already being tracked for `output`'s screen (every identity, if there is
    * no output to scope by), via [[DamageAccumulator.accumulateBuffers]] -- called unconditionally on every frame,
    * regardless of which identity (if any) this specific frame draws into, so a pixel buffer sitting idle through
    * several frames still accrues what each of them changed.
    */
  def accumulateBufferDamage(output: Option[FrameOutput], damage: Damage): Unit =
    val screenOwners = bufferScreen.snapshot
    bufferDamage.replaceAll { tracked =>
      val scoped = output match
        case None => tracked
        case Some(value) =>
          tracked.filter { case (key, _) => screenOwners.get(key).forall(_ == value.screenToken) }
      val updated = DamageAccumulator.accumulateBuffers(scoped, damage)
      tracked ++ updated
    }

  /** Reports and resets what has accumulated for `persistenceKey` since it was last drawn into, via
    * [[DamageAccumulator.observeBufferDraw]] -- `Damage.Everything` if this is the first time this identity has been
    * seen, since an untracked identity's pixels cannot be trusted at all, not merely assumed unchanged. Also records
    * `output`'s screen as this identity's owner, so future [[accumulateBufferDamage]] calls scope correctly.
    */
  def drainBufferDamage(output: Option[FrameOutput], persistenceKey: SurfaceContentIdentity): Damage =
    output.foreach(value => bufferScreen.put(persistenceKey, value.screenToken))
    val wasTracked = bufferDamage.get(persistenceKey).isDefined
    val observed = bufferDamage.modify { tracked =>
      val (obs, updated) = DamageAccumulator.observeBufferDraw(tracked, persistenceKey)
      (updated, obs)
    }
    if wasTracked then observed else Damage.Everything

  /** Records `paneIds`/`inputs` as this identity's current draw state and reports whether either differs from what was
    * remembered -- a pane appearing or disappearing without a layout-reference change (an empty buffer gaining
    * content), or a render parameter `DamageProducer` cannot see because it isn't part of `AppState` (a window resize,
    * a font swap), both mean the accumulated buffer damage alone cannot be trusted for this frame.
    */
  def drawStateChanged(
    persistenceKey: SurfaceContentIdentity,
    paneIds: Set[PaneId],
    inputs: RenderInputs
  ): Boolean =
    val next = DrawState(paneIds, inputs)
    bufferDrawState.modify { tracked =>
      val previous = tracked.get(persistenceKey)
      (tracked.updated(persistenceKey, next), !previous.contains(next))
    }

  /** Folds `damage` into the screen's own accumulated total for `output`'s screen, via
    * [[DamageAccumulator.accumulateScreen]]. Distinct from [[accumulateBufferDamage]] because exactly one buffer is
    * ever on screen at a time, so there is only ever one running total to fold into, not one per tracked identity.
    */
  def accumulateScreenDamage(output: Option[FrameOutput], damage: Damage): Unit =
    output.foreach { value =>
      screenDamage.replaceAll { tracked =>
        val current = tracked.getOrElse(value.screenToken, Damage.Nothing)
        tracked.updated(value.screenToken, DamageAccumulator.accumulateScreen(current, damage))
      }
    }

  /** Reports and resets what has accumulated for the screen since it was last published to, via
    * [[DamageAccumulator.observeScreenPublish]] -- `Damage.Everything` when there is no output to bound a repaint
    * against, or this is the first publish this screen has ever been tracked for.
    */
  def drainScreenDamage(output: Option[FrameOutput]): Damage =
    output match
      case None => Damage.Everything
      case Some(value) =>
        val wasTracked = screenDamage.get(value.screenToken).isDefined
        val observed = screenDamage.modify { tracked =>
          val current      = tracked.getOrElse(value.screenToken, Damage.Nothing)
          val (obs, reset) = DamageAccumulator.observeScreenPublish(current)
          (tracked.updated(value.screenToken, reset), obs)
        }
        if wasTracked then observed else Damage.Everything

  /** As [[drawStateChanged]], but for the screen's own published pane set -- distinct because the screen shows the
    * previous frame while a surface's own preserved pixels come from the one before that (see [[screenDamage]]).
    * Records `paneIds` as it compares, so call it on every frame, ahead of any condition that could skip it.
    */
  def screenPaneIdsChanged(output: Option[FrameOutput], paneIds: Set[PaneId]): Boolean =
    output match
      case None => true
      case Some(value) =>
        screenPaneIds.modify { tracked =>
          val previous = tracked.get(value.screenToken)
          (tracked.updated(value.screenToken, paneIds), !previous.contains(paneIds))
        }

/** Stateless utilities alongside [[RendererFrameState]]'s instance-scoped caches -- these read no cache, so they stay
  * plain functions rather than instance methods, callable without any particular owner's instance.
  */
object RendererFrameState:

  def apply(capacity: Int): RendererFrameState = new RendererFrameState(capacity)

  def renderInputsFor(context: RenderContext, viewportSize: ViewportSize): RenderInputs =
    RenderInputs(
      viewportSize,
      context.codeFont,
      context.textFont,
      context.uiFont,
      context.cellMetrics,
      context.uiMetrics,
      context.cursorVisible,
      context.cursorColorOverride
    )
