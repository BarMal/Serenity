package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference
import javax.swing.JPanel

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{Event, InsertChar, PageDown, ScrollDown, ScrollUp}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{BundledInterFont, PixelRect, ViewportSize}
import com.serenity.ui.renderer.{
  FrameImage,
  FrameOutput,
  FrameSurfaceFactory,
  FrameSurfaceRequest,
  RendererFramePlanner,
  ScreenIdentity
}
import com.serenity.ui.skia.{SkiaRasterSurfaceFactory, WatchedImageLayer}
import com.serenity.ui.terminal.{SwingCanvasGeometry, SwingPresentationSite}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The editor's own frames of a scrolled document, given to the GPU layer as moved images and to the raster arm as one:
  * both have to show the same pixels after every frame (#2489).
  */
class LayerScrollSessionSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given Balance = Balance.default

  private val Width  = 700
  private val uiFont = BundledInterFont.spec(12f)

  /** A frame of the session: what the window shows, at which font size and window height. */
  final private case class Step(state: AppState, damage: Damage, fontSize: Float, height: Int)

  final private class Arm(factory: FrameSurfaceFactory, scale: Double):
    val raster         = new AtomicReference(Option.empty[FrameImage])
    private val canvas = new JPanel
    private val caches = FrameCountScenarios.pinnedInterCaches()
    private val screen = ScreenIdentity(canvas)

    def draw(step: Step): Unit =
      canvas.setSize(Width, step.height)
      val code    = BundledInterFont.spec(step.fontSize)
      val text    = BundledInterFont.spec(step.fontSize + 2f)
      val metrics = TestMeasure.cellMetrics(code)
      val grid    = ViewportSize(Width / metrics.charWidth, step.height / metrics.lineHeight)
      val region  = new AtomicReference(Option.empty[List[PixelRect]])
      val surface = factory.create(
        FrameSurfaceRequest(
          metrics,
          code,
          SwingCanvasGeometry.of(canvas).copy(deviceScale = DeviceScale(scale, scale)),
          SwingPresentationSite(canvas),
          image => raster.set(Some(image)),
          (w, h, opaque) => FrameImage(w, h, opaque),
          caches.surfaceText,
          caches.backendCaches,
          () => region.get()
        )
      )
      val _ = RendererFramePlanner.renderFrame(
        step.state,
        cursorVisible = false,
        surface,
        grid,
        caches.authoritativeScene.forState(step.state, grid, code, text),
        code,
        text,
        uiFont,
        metrics,
        TestMeasure.cellMetrics(uiFont),
        None,
        Some(FrameOutput(screen, region)),
        step.damage,
        caches = caches
      )

  private def session(tall: Int): List[Step] =
    val metrics = TestMeasure.cellMetrics(BundledInterFont.spec(12f))
    val grid    = ViewportSize(Width / metrics.charWidth, tall / metrics.lineHeight)
    val (manager, _) = LaptopFrameBenchmarks.stateManagerHolding(
      EnglishProse.document(paragraphs = 60, misspellingEvery = 40).text,
      FrameCountScenarios.pinnedConfig,
      cursorLine = 20,
      cursorColumn = 10,
      grid = grid
    )
    def now(): AppState = manager.getCurrentState.unsafeRunSync()
    val start           = Step(now(), Damage.Everything, 12f, tall)
    def after(last: Step, events: Event*): Step =
      events.foreach(manager.applyEvent(_).unsafeRunSync())
      val next = now().copy(persisted = now().persisted.copy(theme = last.state.persisted.theme))
      last.copy(state = next, damage = DamageProducer.forTransition(last.state, next))
    def again(last: Step)(change: Step => Step): Step = change(last).copy(damage = Damage.Everything)
    val light                                         = Theme.light
    val changes = List[Step => Step](
      after(_, ScrollDown(3)),
      after(_, ScrollDown(3)),
      after(_, ScrollDown(1), InsertChar('q')),
      after(_, ScrollUp(2)),
      after(_, ScrollDown(3), InsertChar('w'), InsertChar('x')),
      again(_)(_.copy(height = tall - 90)),
      after(_, ScrollDown(3)),
      again(_)(step => step.copy(state = step.state.copy(persisted = step.state.persisted.copy(theme = light)))),
      after(_, ScrollDown(2)),
      again(_)(_.copy(fontSize = 15f)),
      after(_, ScrollDown(2)),
      after(_, ScrollDown(400)),
      after(_, ScrollUp(3)),
      after(_, PageDown)
    ) ++ List.fill(20)((last: Step) => after(last, ScrollDown(3)))
    changes.scanLeft(start)((last, change) => change(last))

  "A scrolled document" should "look on the GPU layer as it does on the raster arm, frame after frame, at every scale" in {
    val steps = session(tall = 500)
    List(1.0, 1.25, 2.0).foreach { scale =>
      val shown  = new WatchedImageLayer
      val layer  = Arm(shown.factory, scale)
      val raster = Arm(SkiaRasterSurfaceFactory, scale)
      steps.zipWithIndex.foreach { (step, index) =>
        layer.draw(step)
        raster.draw(step)
        val expected = raster.raster.get.getOrElse(fail("the raster arm showed nothing")).argb.map(_ & 0xffffff)
        val got      = shown.pixels.getOrElse(fail("the layer was given nothing"))
        withClue(s"scale $scale, frame $index: ") {
          got.length shouldBe expected.length
          got.indices.count(i => got(i) != expected(i)) shouldBe 0
        }
      }
    }
  }

  it should "send the layer only a small part of the window for each scroll" in {
    val shown = new WatchedImageLayer
    val layer = Arm(shown.factory, 2.0)
    session(tall = 1010).foreach(layer.draw)
    val steady = shown.uploadedRows.takeRight(20)
    steady.sum.toDouble / steady.size should be < 0.4 * 2 * 920
  }
