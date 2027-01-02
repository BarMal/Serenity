package com.serenity.perf

import java.lang.management.ManagementFactory
import java.util.concurrent.atomic.AtomicReference

import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.ChromeOn
import com.serenity.app.{PanelAnimator, PanelClock, RuntimeDisplayState, SdlFramePainter, SdlGuiWindow}
import com.serenity.config.AppConfig
import com.serenity.diagnostics.FrameTimings
import com.serenity.keystroke.events.{Event, ModalDismiss, ModalInsertChar, ToggleCommandRunner}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ReleasesStateManagers, SdlNativeTest, TestFontSpecs, TestMeasure}
import com.serenity.ui.animation.{AnimationPose, AnimationSchedule, PanelMove, Transition}
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.display.RefreshRate
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{DevicePixels, ScreenIdentity, SurfaceGeometry, SurfaceView}
import com.serenity.ui.sdl.{RotatedBuffers, Sdl, SdlWindow, WindowBuffers}
import com.serenity.ui.skia.{PresentedPixels, ShownFrames, SkiaGlPresenter, SkiaTextCaches}
import org.jetbrains.skia.impl.Stats
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The palette fading in and out of a GL window, its poses played by hand so that nothing waits on time: what every
  * swap shows, and what it costs.
  */
@DoNotDiscover
class PaletteFadeNativeSpec extends AnyFlatSpec with Matchers with ShownFrames with ReleasesStateManagers:

  private given Balance = Balance.default

  private val metrics  = LaptopFrameBenchmarks.cellMetrics
  private val uiFont   = TestFontSpecs.logical("SansSerif", 12f)
  private val animated = ChromeOn.config
  private val still =
    animated.withSurfaceConfig(animated.surfaceConfig.copy(panelAnimation = false))

  private val display = RuntimeDisplayState.Snapshot(
    LaptopFrameBenchmarks.codeFont,
    LaptopFrameBenchmarks.textFont,
    uiFont,
    metrics,
    metrics,
    TestMeasure.cellMetrics(uiFont)
  )

  /** An editor painted into `presenter` by the application's own painter. */
  final private class Editor(
      presenter: SkiaGlPresenter,
      widthPx: Int,
      heightPx: Int,
      scale: Double,
      config: AppConfig = animated
  ):
    private val identity = ScreenIdentity(new Object)
    private val grid     = metrics.viewportSize(widthPx, heightPx)

    private val view = new SurfaceView:
      def metrics: CellMetrics       = LaptopFrameBenchmarks.cellMetrics
      def viewportSize: ViewportSize = grid
      def geometry: SurfaceGeometry =
        SurfaceGeometry(
          widthPx,
          heightPx,
          DeviceScale(scale, scale),
          identity,
          Some(DevicePixels((widthPx * scale).toInt, (heightPx * scale).toInt))
        )

    private val (manager, _) =
      LaptopFrameBenchmarks.proseStateManager(paragraphs = 30, config, cursorLine = 2, grid = grid)
    private val asked    = new AtomicReference(Option.empty[PanelMove])
    private val posed    = new AtomicReference(Option.empty[AnimationPose])
    private val failures = new AtomicReference(Vector.empty[String])
    private val shown    = new AtomicReference(manager.getCurrentState.unsafeRunSync())

    val caches   = TestMeasure.renderCaches()
    val animator = PanelAnimator(SdlGuiWindow.stageOf(presenter))
    presenter.panelFrom(() => animator.shown)

    private val painter = SdlFramePainter(
      presenter,
      () => view,
      reason => failures.updateAndGet(_ :+ reason): Unit,
      FrameTimings(),
      _ => (),
      _ => (),
      animator,
      new PanelClock:
        def play(move: PanelMove): Unit = asked.set(Some(move))
        def stop(): Unit                = asked.set(None)
    )

    def moves: Option[PanelMove] = asked.get

    def reported: Vector[String] = failures.get

    private def paint(state: AppState, damage: Damage, cursorVisible: Boolean): Unit =
      painter.paintFull(state, cursorVisible, None, display, damage, caches)
      await(presenter.drained())

    def start(): Unit = paint(shown.get, Damage.Everything, cursorVisible = true)

    def after(event: Event, cursorVisible: Boolean = true): Unit =
      manager.applyEvent(event).unsafeRunSync()
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      val next   = manager.getCurrentState.unsafeRunSync()
      val before = shown.getAndSet(next)
      paint(next, DamageProducer.forTransition(before, next), cursorVisible)

    def blink(cursorVisible: Boolean): Unit =
      painter.paintCursor(shown.get, cursorVisible, None, display, Damage.Nothing, caches)
      await(presenter.drained())

    private def transition(): (PanelMove, Transition) =
      val move = asked.get.getOrElse(fail("no move was asked for"))
      move -> Transition(posed.get.getOrElse(move.from), move.to, move.duration, fadeShare = move.fadeShare)

    /** Every pose of the move asked for, as the clock ticks them at `hz`. */
    def poses(hz: Double): Vector[AnimationPose] =
      val (move, path) = transition()
      val interval     = AnimationSchedule.frameInterval(RefreshRate(hz, assumed = false))
      (0L to AnimationSchedule.lastTick(interval, move.duration)).toVector.map(tick =>
        path.poseAt(AnimationSchedule.timeOf(tick, interval, move.duration))
      )

    def pose(next: AnimationPose): Unit =
      posed.set(Some(next))
      animator.onPose(Some(next)).unsafeRunSync()

    def finish(): Unit =
      posed.set(None)
      animator.onPose(None).unsafeRunSync()
      asked.set(None)

    def play(hz: Double): Int =
      val all = poses(hz)
      all.foreach(pose)
      finish()
      all.size

  private val (width, height) = (900, 600)

  /** What every swap of `script` showed, on buffers of which `count` go round. */
  private def shownBy(scale: Double, config: AppConfig = animated, count: Int = 2, tellsAge: Boolean = true)(
    script: Editor => Unit
  ): Run =
    run(count, tellsAge, (width * scale).toInt, (height * scale).toInt) { window =>
      val editor = Editor(window.presenter, width, height, scale, config)
      editor.start()
      script(editor)
      editor.reported shouldBe empty
    }

  /** Nothing differs by more than one level of a channel: the corners of a panel drawn by itself are blended with the
    * page only as it is shown, and that rounds once more.
    */
  private def same(one: Array[Byte], other: Array[Byte]): Unit =
    one should have size other.length
    one.indices.filter(i => math.abs((one(i) & 0xff) - (other(i) & 0xff)) > 1) shouldBe empty: Unit

  for scale <- List(1.0, 1.5, 2.0) do
    s"The palette faded in at ${scale}x" should "be, at rest, the palette drawn in the page" taggedAs SdlNativeTest in {
      val faded = shownBy(scale) { editor =>
        editor.after(ToggleCommandRunner)
        val _ = editor.play(60)
      }
      val drawn = shownBy(scale, still)(_.after(ToggleCommandRunner))
      same(faded.shown.last, drawn.shown.last)
    }

    it should s"go back into the page with the next caret blink at ${scale}x, and look no different" taggedAs SdlNativeTest in {
      val blinking = shownBy(scale) { editor =>
        editor.after(ToggleCommandRunner)
        val _ = editor.play(60)
        editor.animator.shown should not be empty
        editor.blink(cursorVisible = true)
        editor.animator.shown shouldBe empty
      }
      same(blinking.shown.last, blinking.shown(blinking.shown.size - 2))
    }

    it should s"leave the page at ${scale}x as it was before it came" taggedAs SdlNativeTest in {
      val run = shownBy(scale) { editor =>
        editor.after(ToggleCommandRunner)
        val _ = editor.play(60)
        editor.after(ModalDismiss)
        val _ = editor.play(60)
        editor.animator.shown shouldBe empty
      }
      same(run.shown.last, run.shown.head)
    }

  for count <- List(1, 2, 3) do
    s"Fading over $count buffers" should "show what copying every frame whole does" taggedAs SdlNativeTest in {
      def script(editor: Editor): Unit =
        editor.after(ToggleCommandRunner)
        val opening = editor.poses(60)
        opening.take(6).foreach(editor.pose)
        editor.after(ModalInsertChar('s'))
        opening.drop(6).foreach(editor.pose)
        editor.finish()
        editor.blink(cursorVisible = false)
        editor.after(ModalDismiss)
        val _ = editor.play(60)
      val whole   = shownBy(1.0, count = count, tellsAge = false)(script)
      val partial = shownBy(1.0, count = count)(script)
      partial.shown should have size whole.shown.size
      differences(whole.shown, partial.shown, width, height) shouldBe empty
    }

  "A palette that zooms as it opens" should "show what copying every frame whole does, and come to rest the same" taggedAs SdlNativeTest in {
    val zooming = animated.withSurfaceConfig(animated.surfaceConfig.copy(openingZoom = true))
    def script(editor: Editor): Unit =
      editor.after(ToggleCommandRunner)
      editor.poses(60).head.scale should be < 1f
      val _ = editor.play(60)
    val whole   = shownBy(1.0, zooming, tellsAge = false)(script)
    val partial = shownBy(1.0, zooming)(script)
    differences(whole.shown, partial.shown, width, height) shouldBe empty
    same(partial.shown.last, shownBy(1.0, still)(_.after(ToggleCommandRunner)).shown.last)
  }

  "A letter typed while the palette fades in" should "be in it, and leave it fading" taggedAs SdlNativeTest in {
    val typed = shownBy(1.0) { editor =>
      editor.after(ToggleCommandRunner)
      val opening = editor.poses(60)
      opening.take(6).foreach(editor.pose)
      editor.after(ModalInsertChar('s'))
      editor.animator.shown.map(_.opacity) shouldBe Some(opening(5).opacity)
      opening.drop(6).foreach(editor.pose)
      editor.finish()
    }
    val drawn = shownBy(1.0, still) { editor =>
      editor.after(ToggleCommandRunner)
      editor.after(ModalInsertChar('s'))
    }
    same(typed.shown.last, drawn.shown.last)
  }

  "A palette dismissed while it fades in" should "turn round from where it is" taggedAs SdlNativeTest in {
    val run = shownBy(1.0) { editor =>
      editor.after(ToggleCommandRunner)
      val reached = editor.poses(60).take(4)
      reached.foreach(editor.pose)
      editor.after(ModalDismiss)
      editor.poses(60).head shouldBe reached.last
      editor.moves.map(_.to.opacity) shouldBe Some(0f)
      val _ = editor.play(60)
    }
    same(run.shown.last, run.shown.head)
  }

  "A palette that leaves" should "hide the document's caret for as long as it hides the text" taggedAs SdlNativeTest in {
    val covered = new AtomicReference(Vector.empty[Int])
    val run = shownBy(1.0) { editor =>
      editor.after(ToggleCommandRunner)
      val _ = editor.play(60)
      editor.blink(cursorVisible = false)
      editor.after(ModalDismiss)
      val area = editor.animator.shown.getOrElse(fail("nothing is leaving")).area
      covered.set(
        (for
          y <- area.getTop.toInt + 1 until area.getBottom.toInt - 1
          x <- area.getLeft.toInt + 20 until area.getRight.toInt - 20
        yield ((height - 1 - y) * width + x) * 4).toVector
      )
    }
    val List(still, leaving) = run.shown.takeRight(2).toList: @unchecked
    covered.get should not be empty
    covered.get.filter(at => (0 until 4).exists(n => math.abs(still(at + n) - leaving(at + n)) > 1)) shouldBe empty
  }

  "With the setting off, the palette" should "be in the page at once, with nothing asked of the clock" taggedAs SdlNativeTest in {
    val _ = shownBy(1.0, still) { editor =>
      editor.after(ToggleCommandRunner)
      editor.moves shouldBe None
      editor.animator.shown shouldBe None
    }
  }

  /** What one fade cost: what each present covered, and the whole of the rest. `skiaCalls` and `jvmBytes` are the
    * median pose's, as garbage Skia left earlier is closed while the fade plays.
    */
  final private case class Cost(
      poses: Int,
      presents: Vector[PresentedPixels],
      frames: Int,
      shapings: Long,
      jvmBytes: Long,
      skiaCalls: Long,
      skiaObjectsKept: Int
  )

  private def median(all: Vector[Long]): Long = all.sorted.apply(all.size / 2)

  private val allocation = ManagementFactory.getThreadMXBean match
    case bean: com.sun.management.ThreadMXBean => bean
    case other                                 => fail(s"no allocation counter in $other")

  /** So far: bytes the render thread allocated on the JVM's heap, calls into Skia, and objects of Skia's left open. */
  private def allocated(presenter: SkiaGlPresenter): (Long, Long, Int) =
    val seen = new AtomicReference((0L, 0L, 0))
    presenter.afterQueued(() =>
      seen.set(
        (
          allocation.getThreadAllocatedBytes(Thread.currentThread.threadId),
          Stats.INSTANCE.getNativeCalls,
          Stats.INSTANCE.getAllocated.values.asScala.map(_.intValue).sum
        )
      )
    )
    await(presenter.drained())
    seen.get

  private def fadeCost(hz: Double, opening: Boolean, buffers: Int): Cost =
    val (wide, high) = (LaptopFrameBenchmarks.LogicalWidthPx, LaptopFrameBenchmarks.LogicalHeightPx)
    def rotated(sdl: Sdl, window: SdlWindow): WindowBuffers =
      RotatedBuffers(sdl, window, buffers, wide * 2, high * 2, tellsAge = true)
    onWindowOf(wide * 2, high * 2) { window =>
      SkiaGlPresenter.open(window, buffers = rotated).use {
        case Left(error) => IO.raiseError(new AssertionError(error.describe))
        case Right(presenter) =>
          IO.blocking {
            val editor = Editor(presenter, wide, high, 2.0)
            editor.start()
            // Every buffer has shown the page before anything moves.
            (0 until buffers).foreach(_ => editor.blink(cursorVisible = true))
            // The first fade is the warm-up: what it loads and links is not the cost of a fade.
            editor.after(ToggleCommandRunner)
            val _ = editor.play(hz)
            editor.after(ModalDismiss)
            if opening then
              val _ = editor.play(hz)
              editor.after(ToggleCommandRunner)
            val seen = new AtomicReference(Vector.empty[PresentedPixels])
            presenter.onPixelsPresented(pixels => seen.updateAndGet(_ :+ pixels): Unit)
            val shaped   = SkiaTextCaches.of(editor.caches.backendCaches).shapedText
            val drawn    = presenter.drawnFrames
            val shapings = shaped.shapings
            Stats.INSTANCE.setEnabled(true)
            val poses = editor.poses(hz)
            val readings = allocated(presenter) +: poses.map { next =>
              editor.pose(next)
              allocated(presenter)
            }
            editor.finish()
            await(presenter.drained())
            Stats.INSTANCE.setEnabled(false)
            val steps = readings.zip(readings.drop(1))
            Cost(
              poses.size,
              seen.get,
              presenter.drawnFrames - drawn,
              shaped.shapings - shapings,
              median(steps.map((before, after) => after._1 - before._1)),
              median(steps.map((before, after) => after._2 - before._2)),
              readings.last._3 - readings.head._3
            )
          }
      }
    }

  /** The palette is 1,152 by 930 device pixels here and travels up to 28 of them. */
  private val MaxMotionPixels = 1_110_000L

  /** Measured: 16,064 to 23,808 bytes, more with more buffers to account for, and 40 calls fading in, 43 fading out. */
  private val MaxMotionBytes     = 28_000L
  private val MaxMotionSkiaCalls = 45L

  for
    hz      <- List(60.0, 144.0)
    opening <- List(true, false)
    buffers <- List(1, 2, 3)
  do
    s"Fading the palette ${if opening then "in" else "out"} at ${hz.toInt} Hz and 2x over $buffers buffers" should
      "present each pose once, over little more than the palette, and draw nothing" taggedAs SdlNativeTest in {
        val cost = fadeCost(hz, opening, buffers)
        cost.presents should have size cost.poses
        cost.frames shouldBe 0
        cost.shapings shouldBe 0L
        cost.presents.map(_.swapped).max should be <= MaxMotionPixels
        cost.presents.map(_.panel).max should be <= MaxMotionPixels
        // A buffer last shown before the page under the fade changed is brought up to date whole, once.
        cost.presents.drop(buffers - 1).map(_.copied).max should be <= MaxMotionPixels
        cost.jvmBytes should be <= MaxMotionBytes
        cost.skiaCalls should be <= MaxMotionSkiaCalls
        cost.skiaObjectsKept should be <= 0
      }
