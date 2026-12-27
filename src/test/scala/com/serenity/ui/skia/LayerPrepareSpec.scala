package com.serenity.ui.skia

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import javax.swing.JPanel

import scala.annotation.tailrec

import com.serenity.state.models.PointerShape
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.{FrameImage, FrameSurfaceFactory, FrameSurfaceRequest, LayerPresenter}
import com.serenity.ui.terminal.{SwingCanvasGeometry, SwingPresentationSite, SwingWindow}
import org.jetbrains.skia.Picture
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A window's GPU layer can be made as soon as the window is shown, while the editor's first state is still being
  * built, instead of inside the first frame. Made early or late, it is made once, handed to the window with the first
  * frame, and the first frame is drawn at the size and scale that frame asks for.
  */
class LayerPrepareSpec extends AnyFlatSpec with Matchers:

  /** Whether `thread` is blocked on a lock before `deadlineNanos`, polled without sleeping. */
  @tailrec private def blockedWithin(thread: Thread, deadlineNanos: Long): Boolean =
    if thread.getState == Thread.State.BLOCKED then true
    else if System.nanoTime() >= deadlineNanos then false
    else
      Thread.onSpinWait()
      blockedWithin(thread, deadlineNanos)

  final private class FakeHost extends LayerHost:
    val images                          = new AtomicReference(List.empty[LayerImage])
    def baseAvailable: Boolean          = images.get.nonEmpty
    def publish(picture: Picture): Unit = ()
    def publishImage(image: LayerImage): Unit =
      val _ = images.updateAndGet(image :: _)
    def showOverlay(thumbs: List[com.serenity.ui.renderer.ThumbPaint], carets: List[SwingWindow.CaretPaint]): Unit = ()
    def setCursor(shape: PointerShape): Unit                                                                       = ()
    def dispose(): Unit                                                                                            = ()
    def onRendered(callback: () => Unit): Unit                                                                     = ()
    def renderApi: String = "FAKE"

  final private class Harness(build: JPanel => LayerHost, fallback: FrameSurfaceFactory = SkiaRasterSurfaceFactory):
    val canvas = new JPanel
    canvas.setSize(100, 60)
    val caches   = TestMeasure.renderCaches()
    val builds   = new AtomicInteger(0)
    val attached = new AtomicReference(List.empty[LayerPresenter])
    val shown    = new AtomicReference(List.empty[FrameImage])

    val factory = new LayerSurfaceFactory(
      canvas =>
        builds.incrementAndGet()
        build(canvas)
      ,
      fallback,
      LayerFrames.Image
    )

    val site = SwingPresentationSite(canvas)

    def frame(scale: Double = 1.0): Unit =
      val request = FrameSurfaceRequest(
        CellMetrics(8, 16, 12),
        TestFontSpecs.logical("Monospaced", 12),
        SwingCanvasGeometry.of(canvas).copy(deviceScale = DeviceScale(scale, scale)),
        site,
        image =>
          val _ = shown.updateAndGet(image :: _)
        ,
        FrameImage(_, _, _),
        caches.surfaceText,
        caches.backendCaches,
        () => None,
        attachLayer = presenter =>
          val _ = attached.updateAndGet(presenter :: _)
      )
      val surface = factory.create(request)
      surface.pixels.fillPixelRect(0, 0, 10, 10, RenderColor.fromRgba(200, 30, 30))
      surface.flush()

  "A layer prepared when the window is shown" should "be the one the first frame draws on, made once" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host)
    harness.factory.prepare(harness.site)
    harness.frame()
    harness.frame()
    (harness.builds.get, host.images.get.size, harness.shown.get.size) shouldBe ((1, 2, 0))
  }

  it should "be handed to the window with the first frame, and only then" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host)
    harness.factory.prepare(harness.site)
    val beforeFirstFrame = harness.attached.get.size
    harness.frame()
    harness.frame()
    (beforeFirstFrame, harness.attached.get) shouldBe ((0, List(host)))
  }

  it should "be made once when the first frame asks for it while it is still being made" in {
    val building = new CountDownLatch(1)
    val release  = new CountDownLatch(1)
    val host     = new FakeHost
    val harness = new Harness(_ =>
      building.countDown()
      release.await(10, TimeUnit.SECONDS)
      host
    )
    val preparing = new Thread(() => harness.factory.prepare(harness.site))
    preparing.start()
    building.await(10, TimeUnit.SECONDS)
    val framing = new Thread(() => harness.frame())
    framing.start()
    // The first frame is let go only once it is waiting on the layer being made.
    val waited = blockedWithin(framing, System.nanoTime() + 10_000_000_000L)
    release.countDown()
    preparing.join(10000)
    framing.join(10000)
    (waited, harness.builds.get, host.images.get.size, harness.attached.get) shouldBe ((true, 1, 1, List(host)))
  }

  it should "leave the window on the fallback surface when it cannot be made, without trying again" in {
    val harness = new Harness(_ => throw new IllegalStateException("no GL context"))
    harness.factory.prepare(harness.site)
    harness.frame()
    harness.frame()
    (harness.builds.get, harness.shown.get.size, harness.attached.get) shouldBe ((1, 2, Nil))
  }

  it should "draw the first frame at the size and scale that frame asks for, not those of when it was made" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host)
    harness.factory.prepare(harness.site)
    harness.canvas.setSize(140, 90)
    harness.frame(scale = 2.0)
    host.images.get.map(image => (LayerImages.widthPx(image), LayerImages.heightPx(image))) shouldBe List((280, 180))
  }
