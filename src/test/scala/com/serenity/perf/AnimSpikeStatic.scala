package com.serenity.perf

import java.lang.management.ManagementFactory

import cats.effect.unsafe.IORuntime
import com.serenity.diagnostics.{FrameCounter, FrameCounts}
import com.serenity.keystroke.events.{
  Event,
  InsertChar,
  LspEvent,
  ModalInsertChar,
  OpenFind,
  ToggleCommandRunner
}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.models.{AppState, CursorPosition, Damage, SurfaceId}
import com.serenity.testkit.{StateManagerOwner, TestMeasure}
import com.serenity.ui.layout.{PanelPosition, ViewportSize}
import com.serenity.ui.renderer.ScreenIdentity
import com.serenity.{DockedPanelFixtures, SkiaFrames}
import com.serenity.document.DocumentOutline
import com.serenity.state.models.SurfaceContent

/** Animation spike, static half (unmerged): what today's surface frames cost and publish, to size a bounded publish for
  * floating surfaces and a cached panel image before any motion is built. Each scenario is a keystroke-sized change,
  * drawn back and forth on one persisting Skia CPU raster surface; only the forward frame is timed.
  */
object AnimSpikeStatic:

  given Balance = Balance.default

  private val Width  = FrameCountScenarios.LogicalWidthPx
  private val Height = FrameCountScenarios.LogicalHeightPx
  private val cells  = FrameCountScenarios.cellMetrics
  private val grid   = ViewportSize(Width / cells.charWidth, Height / cells.lineHeight)

  private val Warmups    = 30
  private val Iterations = 80

  private val Counters = List(
    FrameCounter.PresentAreaPx,
    FrameCounter.RasterPx,
    FrameCounter.RowsDrawn,
    FrameCounter.RunsDrawn,
    FrameCounter.ChromePainted
  )

  final private class Frames(scale: Double):
    private val frame  = SkiaFrames.newFrame(math.ceil(Width * scale).toInt, math.ceil(Height * scale).toInt)
    private val caches = TestMeasure.renderCaches()
    private val screen = ScreenIdentity(this)

    def render(state: AppState, damage: Damage, counting: Boolean = false): FrameCounts =
      caches.frameCounters.setEnabled(counting)
      val surface = SkiaFrames.surfaceOver(
        frame,
        cells,
        FrameCountScenarios.codeFontSpec,
        Width,
        Height,
        scale,
        persists = true,
        caches,
        Some(screen)
      )
      FrameCountScenarios.planFrame(state, damage, surface, caches, screen)
      val counts = caches.frameCounters.lastFrame
      caches.frameCounters.setEnabled(false)
      counts

  final private case class Scenario(name: String, before: AppState, after: AppState)

  private val outline = SurfaceId("outline")

  private def docked(state: AppState): AppState =
    val headings = state.activeBuffer.toList.flatMap(DocumentOutline.forBuffer)
    DockedPanelFixtures.dock(state, outline, SurfaceContent.Outline(headings, None), PanelPosition.Left, 30)

  /** The state after `setup`, and after `setup` and then `key`, from a live state manager so the damage is the app's. */
  private def keyed(setup: List[Event], key: Event, prepare: AppState => AppState = identity)(using
    IORuntime,
    StateManagerOwner
  ): (AppState, AppState) =
    val (stateManager, _) =
      LaptopFrameBenchmarks.proseStateManager(config = FrameCountScenarios.pinnedConfig, grid = grid)
    stateManager.updateState(prepare).unsafeRunSync()
    setup.foreach(event => stateManager.applyEvent(event).unsafeRunSync())
    stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()
    val before = stateManager.getCurrentState.unsafeRunSync()
    stateManager.applyEvent(key).unsafeRunSync()
    stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()
    (before, stateManager.getCurrentState.unsafeRunSync())

  private def caretOf(state: AppState): CursorPosition =
    state.activeBuffer.flatMap(_.editing.cursorPositions.headOption).getOrElse(CursorPosition(0, 0))

  private def scenarios(using IORuntime, StateManagerOwner): List[Scenario] =
    val (docBefore, docAfter) = keyed(List(InsertChar('x')), InsertChar('y'))
    val (palBefore, palAfter) = keyed(List(ToggleCommandRunner, ModalInsertChar('s')), ModalInsertChar('a'))
    val (findBefore, findAfter) =
      keyed(OpenFind :: "lore".toList.map(ModalInsertChar(_)), ModalInsertChar('m'))
    val completion = keyed(Nil, InsertChar('x'))._2
    val anchor     = caretOf(completion)
    val (compBefore, compAfter) =
      keyed(
        List(InsertChar('x'), LspEvent.LspCompletionReceived(List("lorem", "loremipsum", "lore", "lord"), anchor)),
        LspEvent.LspCompletionReceived(List("lorem", "loremipsum"), anchor)
      )
    val (panelDocBefore, panelDocAfter) = keyed(List(InsertChar('x')), InsertChar('y'), docked)
    val (panelPalBefore, panelPalAfter) =
      keyed(List(ToggleCommandRunner, ModalInsertChar('s')), ModalInsertChar('a'), docked)
    List(
      Scenario("doc_keystroke", docBefore, docAfter),
      Scenario("palette_keystroke", palBefore, palAfter),
      Scenario("find_keystroke", findBefore, findAfter),
      Scenario("completion_update", compBefore, compAfter),
      Scenario("panel.doc_keystroke", panelDocBefore, panelDocAfter),
      Scenario("panel.palette_keystroke", panelPalBefore, panelPalAfter)
    )

  private val threads = ManagementFactory.getPlatformMXBean(classOf[com.sun.management.ThreadMXBean])

  private def measure(scenario: Scenario, scale: Double): String =
    val frames   = Frames(scale)
    val forward  = DamageProducer.forTransition(scenario.before, scenario.after)
    val backward = DamageProducer.forTransition(scenario.after, scenario.before)
    val _        = frames.render(scenario.before, Damage.Everything)
    (1 to Warmups).foreach { _ =>
      val _ = frames.render(scenario.after, forward)
      val _ = frames.render(scenario.before, backward)
    }
    val tid = Thread.currentThread().threadId()
    val samples = (1 to Iterations).map { _ =>
      val bytes0 = threads.getThreadAllocatedBytes(tid)
      val t0     = System.nanoTime()
      val _      = frames.render(scenario.after, forward)
      val nanos  = System.nanoTime() - t0
      val bytes  = threads.getThreadAllocatedBytes(tid) - bytes0
      val _      = frames.render(scenario.before, backward)
      (nanos, bytes)
    }
    val counts = frames.render(scenario.after, forward, counting = true)
    val ms     = samples.map(_._1 / 1e6).sorted
    val alloc  = samples.map(_._2).sorted
    val full   = Width.toLong * Height
    val countText = Counters.map(c => s"${c.label}=${counts(c)}").mkString(" ")
    f"anim.static.${scenario.name}.raster_window.${scale}%.0fx  p50=${ms(ms.size / 2)}%.3f ms  p95=${ms((ms.size * 95) / 100)}%.3f ms" +
      f"  alloc_p50=${alloc(alloc.size / 2) / 1024}%d KiB  present=${counts(FrameCounter.PresentAreaPx) * 100.0 / full}%.1f%%  $countText"

  def main(args: Array[String]): Unit =
    StateManagerOwner.scoped {
      import cats.effect.unsafe.implicits.global
      val all = scenarios
      if args.contains("damage") then
        all.foreach(scenario =>
          println(
            s"${scenario.name}: ${DamageProducer.forTransition(scenario.before, scenario.after).toString.take(300)}" +
              s" | focus ${scenario.before.persisted.focus} -> ${scenario.after.persisted.focus}" +
              s" | surfaces ${scenario.before.runtime.uiSurfaces.map(_.id)} -> ${scenario.after.runtime.uiSurfaces.map(_.id)}" +
              s" | s0 ${scenario.after.runtime.uiSurfaces.headOption.map(_.content.toString.take(200))}"
          )
        )
      else for scale <- List(1.0, 2.0); scenario <- all do println(measure(scenario, scale))
    }
