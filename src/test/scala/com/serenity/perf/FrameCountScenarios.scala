package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import com.serenity.config.AppConfig
import com.serenity.diagnostics.{FrameCounter, FrameCounts}
import com.serenity.keystroke.events.{Event, PageDown, ScrollDown}
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, RenderCaches}
import com.serenity.state.models.*
import com.serenity.testkit.{AwtFonts, StateManagerOwner, TestMeasure}
import com.serenity.ui.benchmark.ShapingTraffic
import com.serenity.ui.layout.{BundledInterFont, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, FrameOutput, RenderSurface, RendererFramePlanner, ScreenIdentity}
import com.serenity.ui.skia.SkiaTestFonts
import com.serenity.ui.tui.TuiFrameCountScenario
import com.serenity.{ChromeOn, SkiaFrames}

/** The fixed interactions whose frame counts the ratchet pins: what the planner decided for each, measured on Skia CPU
  * raster so no window or GPU is involved, plus one typing frame on the terminal surface.
  *
  * Every font is the bundled Inter subset, so the cell grid, the wraps and so the rows a frame draws do not depend on
  * which font the platform maps a logical family to.
  */
private[perf] object FrameCountScenarios:

  given Balance = Balance.default

  val LogicalWidthPx  = 1500
  val LogicalHeightPx = 1000

  private val codeFont                     = BundledInterFont.plain(12f)
  private val textFont                     = BundledInterFont.plain(14f)
  private val uiFont                       = BundledInterFont.plain(12f)
  private[perf] val cellMetrics            = TestMeasure.cellMetrics(codeFont)
  private[perf] def codeFontSpec: FontSpec = AwtFonts.spec(codeFont)
  private val uiMetrics                    = TestMeasure.cellMetrics(uiFont)
  private val viewport = ViewportSize(LogicalWidthPx / cellMetrics.charWidth, LogicalHeightPx / cellMetrics.lineHeight)

  /** The state manager lays out, scrolls and reports damage with the fonts its configuration names, so it names the
    * bundled Inter as well: with the logical `SansSerif` a machine's fonts decide the rows a scroll moves, and so the
    * counts.
    */
  private val pinnedConfig: AppConfig =
    val _ = BundledInterFont.registered
    ChromeOn.config.withFontConfig(
      ChromeOn.config.editorConfig.fontConfig.copy(
        codeFontFamily = "Inter",
        textFontFamily = "Inter",
        uiFontFamily = "Inter",
        fontSize = 12f,
        textFontSize = 14f,
        uiFontSize = 12f
      )
    )

  /** Reported for every surface scenario; the terminal frame also reports [[FrameCounter.TuiBytes]]. */
  val SurfaceCounters: List[FrameCounter] = List(
    FrameCounter.RowsDrawn,
    FrameCounter.RowsPreserved,
    FrameCounter.RunsDrawn,
    FrameCounter.ShapingCalls,
    FrameCounter.PresentAreaPx,
    FrameCounter.ChromePainted
  )

  val IdleScenario = "idle_frame"

  /** One scenario's name and the counters its frame reported. */
  final case class Counted(scenario: String, counters: List[FrameCounter], counts: FrameCounts):

    def entries: Vector[(String, Long)] =
      counters.toVector.map(counter => s"$scenario.${counter.label}" -> counts(counter))

  /** A window's frame loop over one surface that keeps its pixels, counting every frame it draws. */
  trait SurfaceFrames:
    def render(state: AppState, damage: Damage): FrameCounts

  /** The renderer's frame of `state` with `damage` on `surface`, as a window's frame loop draws it. */
  private[perf] def planFrame(
    state: AppState,
    damage: Damage,
    surface: RenderSurface,
    caches: RenderCaches,
    screen: ScreenIdentity
  ): Unit =
    val _ = RendererFramePlanner.renderFrame(
      state,
      cursorVisible = false,
      surface,
      viewport,
      caches.authoritativeScene.forState(state, viewport, AwtFonts.spec(codeFont), AwtFonts.spec(textFont)),
      AwtFonts.spec(codeFont),
      AwtFonts.spec(textFont),
      AwtFonts.spec(uiFont),
      cellMetrics,
      uiMetrics,
      None,
      Some(FrameOutput(screen, new AtomicReference(None))),
      damage,
      caches = caches
    )

  /** A window's frame loop over one persisting Skia CPU raster surface. */
  final private class CountedFrames(scale: Double) extends SurfaceFrames:
    private val frame  = SkiaFrames.newFrame(deviceSize(LogicalWidthPx, scale), deviceSize(LogicalHeightPx, scale))
    private val caches = pinnedInterCaches()
    private val screen = ScreenIdentity(this)
    caches.frameCounters.setEnabled(true)

    def render(state: AppState, damage: Damage): FrameCounts =
      val surface = SkiaFrames.surfaceOver(
        frame,
        cellMetrics,
        codeFont,
        LogicalWidthPx,
        LogicalHeightPx,
        scale,
        persists = true,
        caches,
        Some(screen)
      )
      planFrame(state, damage, surface, caches, screen)
      caches.frameCounters.lastFrame

  /** Frames drawn from scratch over a surface that keeps nothing, the way a window's first paint is drawn. */
  final private class ScratchFrames(scale: Double):
    private val frame  = SkiaFrames.newFrame(deviceSize(LogicalWidthPx, scale), deviceSize(LogicalHeightPx, scale))
    private val caches = pinnedInterCaches()
    caches.frameCounters.setEnabled(true)

    def render(state: AppState): Unit =
      val surface = SkiaFrames.surfaceOver(
        frame,
        cellMetrics,
        codeFont,
        LogicalWidthPx,
        LogicalHeightPx,
        scale,
        persists = false,
        caches,
        None
      )
      val _ = RendererFramePlanner.renderFrame(
        state,
        cursorVisible = false,
        surface,
        viewport,
        caches.authoritativeScene.forState(state, viewport, AwtFonts.spec(codeFont), AwtFonts.spec(textFont)),
        AwtFonts.spec(codeFont),
        AwtFonts.spec(textFont),
        AwtFonts.spec(uiFont),
        cellMetrics,
        uiMetrics,
        None,
        None,
        Damage.Everything,
        caches = caches
      )

    /** What shaping the frame just drawn paid for, as the render benchmark's shaping traffic reads it. */
    def shapings(): Long = ShapingTraffic.Frame.of(caches.frameCounters.drain()).shapings

  private val PinnedInterResource = "/fonts/Inter-Regular-Subset.ttf"

  /** The family Skia is given for the pinned Inter, or why it could not be installed. */
  private[perf] def pinnedInterFamily: Either[String, String] =
    SkiaTestFonts.install(TestMeasure.renderCaches().backendCaches, PinnedInterResource)

  /** Caches whose Skia draws the pinned Inter from its bundled bytes, not from whichever Inter (or fallback) the
    * machine has: the font is loaded into AWT only, and runs split by the typeface's widths.
    */
  private[perf] def pinnedInterCaches(caches: RenderCaches = TestMeasure.renderCaches()): RenderCaches =
    val installed = SkiaTestFonts.install(caches.backendCaches, PinnedInterResource)
    require(installed.isRight, installed.left.getOrElse(""))
    caches

  private def deviceSize(logicalPx: Int, scale: Double): Int = math.ceil(logicalPx * scale).toInt

  /** The prose document's state before and after `events`, from a live `StateManager` so the damage between them is
    * what the app reports for those events.
    */
  private def transition(events: Event*)(using IORuntime, StateManagerOwner): (AppState, AppState) =
    val (stateManager, _) = LaptopFrameBenchmarks.proseStateManager(config = pinnedConfig, grid = viewport)
    val before            = stateManager.getCurrentState.unsafeRunSync()
    events.foreach(event => stateManager.applyEvent(event).unsafeRunSync())
    (before, stateManager.getCurrentState.unsafeRunSync())

  private def counted(scenario: String, counts: FrameCounts): Counted = Counted(scenario, SurfaceCounters, counts)

  private def damagedFrame(scenario: String, newFrames: () => SurfaceFrames, events: Event*)(using
    IORuntime
  )(using StateManagerOwner): Counted =
    val (before, after) = transition(events*)
    val frames          = newFrames()
    val _               = frames.render(before, Damage.Everything)
    counted(scenario, frames.render(after, DamageProducer.forTransition(before, after)))

  private def typingFrame(newFrames: () => SurfaceFrames)(using IORuntime, StateManagerOwner): Counted =
    val (before, after) =
      TypingTransition.of(LaptopFrameBenchmarks.proseStateManager(config = pinnedConfig, grid = viewport)._1)
    val frames = newFrames()
    val _      = frames.render(before, Damage.Everything)
    counted("type_one_char", frames.render(after, DamageProducer.forTransition(before, after)))

  private def firstFrame(newFrames: () => SurfaceFrames)(using IORuntime, StateManagerOwner): Counted =
    val (before, _) = transition()
    counted("first_frame", newFrames().render(before, Damage.Everything))

  private def idleFrame(newFrames: () => SurfaceFrames)(using IORuntime, StateManagerOwner): Counted =
    val (before, _) = transition()
    val frames      = newFrames()
    val _           = frames.render(before, Damage.Everything)
    counted(IdleScenario, frames.render(before, Damage.Nothing))

  /** The same state drawn twice from scratch with one set of caches: the first pays every shaping, the second none. */
  private def coldAndWarmFrames(scale: Double)(using IORuntime, StateManagerOwner): List[Counted] =
    val (state, _) = transition()
    val frames     = ScratchFrames(scale)
    frames.render(state)
    val cold = frames.shapings()
    frames.render(state)
    val warm = frames.shapings()
    List("cold_frame" -> cold, "warm_frame" -> warm).map { (scenario, shapings) =>
      Counted(scenario, List(FrameCounter.ShapingCalls), FrameCounts(Map(FrameCounter.ShapingCalls -> shapings)))
    }

  private def tuiFrame(scenario: String, frame: IO[FrameCounts])(using IORuntime): Counted =
    Counted(scenario, SurfaceCounters :+ FrameCounter.TuiBytes, frame.unsafeRunSync())

  private def tuiFrames()(using IORuntime): Vector[Counted] =
    Vector(
      tuiFrame("tui_typing_frame", TuiFrameCountScenario.typingFrame),
      tuiFrame("tui_wheel_scroll_frame", TuiFrameCountScenario.wheelScrollFrame),
      tuiFrame("tui_page_down_frame", TuiFrameCountScenario.pageDownFrame)
    )

  /** The scenarios a window's frame loop draws, each on a fresh frame loop from `newFrames`, in baseline order. */
  def surfaceScenarios(newFrames: () => SurfaceFrames)(using IORuntime, StateManagerOwner): Vector[Counted] =
    Vector(
      firstFrame(newFrames),
      idleFrame(newFrames),
      typingFrame(newFrames),
      damagedFrame("scroll_1_line", newFrames, ScrollDown(1)),
      damagedFrame("scroll_3_lines", newFrames, ScrollDown(3)),
      damagedFrame("page_down", newFrames, PageDown)
    )

  /** Every scenario at one device scale, in the order the baseline lists them. */
  def measure(scale: Double)(using IORuntime, StateManagerOwner): Vector[Counted] =
    surfaceScenarios(() => CountedFrames(scale)) ++ coldAndWarmFrames(scale) ++ tuiFrames()

  /** Every count of every scenario, keyed `scenario.counter`; the managers the scenarios built are released once they
    * are counted.
    */
  def entries(scale: Double)(using IORuntime): Vector[(String, Long)] =
    StateManagerOwner.scoped(measure(scale).flatMap(_.entries))
