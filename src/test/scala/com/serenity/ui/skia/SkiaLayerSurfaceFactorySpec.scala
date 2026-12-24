package com.serenity.ui.skia

import java.awt.Font
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import javax.swing.JPanel

import com.serenity.state.manager.RenderCaches
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{FrameImage, FrameSurfaceFactory, FrameSurfaceRequest, SurfaceContentIdentity}
import com.serenity.ui.terminal.{LayerPresenter, SwingCanvasGeometry, SwingPresentationSite, SwingWindow}
import org.jetbrains.skia.{Bitmap, Image, Picture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SkiaLayerSurfaceFactorySpec extends AnyFlatSpec with Matchers:

  private val red = RenderColor.fromRgba(200, 30, 30)

  final private class FakeHost extends LayerHost:
    val published              = new AtomicInteger(0)
    val disposed               = new AtomicInteger(0)
    val pictures               = new AtomicReference(List.empty[Picture])
    val images                 = new AtomicReference(List.empty[Image])
    def baseAvailable: Boolean = published.get > 0

    def publish(picture: Picture): Unit =
      published.incrementAndGet()
      pictures.updateAndGet(picture :: _)

    def publishImage(image: Image): Unit =
      published.incrementAndGet()
      images.updateAndGet(image :: _)

    def showOverlay(thumbs: List[com.serenity.ui.renderer.ThumbPaint], carets: List[SwingWindow.CaretPaint]): Unit = ()
    def setCursor(cursor: java.awt.Cursor): Unit                                                                   = ()
    def dispose(): Unit                        = disposed.incrementAndGet()
    def onRendered(callback: () => Unit): Unit = ()
    def renderApi: String                      = "FAKE"

  final private class Harness(
      buildHost: JPanel => LayerHost,
      fallback: FrameSurfaceFactory = SkiaRasterSurfaceFactory,
      frames: LayerFrames = LayerFrames.Picture
  ):
    val canvas = new JPanel
    canvas.setSize(100, 60)
    val caches   = TestMeasure.renderCaches()
    val shown    = new AtomicReference(List.empty[FrameImage])
    val attached = new AtomicReference(List.empty[LayerPresenter])
    val factory  = new LayerSurfaceFactory(buildHost, fallback, frames)

    private def request(caches: RenderCaches, contentPersists: Boolean = true, scale: Double = 1.0) =
      FrameSurfaceRequest(
        CellMetrics(8, 16, 12),
        AwtFonts.spec(new Font(Font.MONOSPACED, Font.PLAIN, 12)),
        SwingCanvasGeometry.of(canvas).copy(deviceScale = DeviceScale(scale, scale)),
        SwingPresentationSite(canvas),
        image =>
          val _ = shown.updateAndGet(image :: _)
        ,
        FrameImage(_, _, _),
        caches.surfaceText,
        caches.backendCaches,
        () => None,
        contentPersists = contentPersists,
        attachLayer = presenter =>
          val _ = attached.updateAndGet(presenter :: _)
      )

    def rawRequest: FrameSurfaceRequest = request(caches)

    /** A frame that paints only `rect` (x, y, width, height), as a damaged frame does when it trusts the surface to
      * have kept the rest.
      */
    def frameOf(
      rect: (Int, Int, Int, Int),
      color: RenderColor,
      contentPersists: Boolean = true,
      scale: Double = 1.0
    ): Unit =
      val (x, y, w, h) = rect
      val surface      = factory.create(request(caches, contentPersists, scale))
      surface.pixels.fillPixelRect(x, y, w, h, color)
      surface.flush()

    def contentKey(contentPersists: Boolean = true): Option[SurfaceContentIdentity] =
      factory.create(request(caches, contentPersists)).persistentContentKey

    /** The same frames drawn by the raster arm, which is what a layer's image frames must look like. */
    def rasterPixels(frames: List[((Int, Int, Int, Int), RenderColor)]): Array[Int] =
      val rasterCaches = TestMeasure.renderCaches()
      val image        = FrameImage(100, 60, opaque = true)
      frames.foreach {
        case ((x, y, w, h), color) =>
          val surface = SkiaRasterSurfaceFactory.create(
            FrameSurfaceRequest(
              CellMetrics(8, 16, 12),
              AwtFonts.spec(new Font(Font.MONOSPACED, Font.PLAIN, 12)),
              SwingCanvasGeometry.of(canvas),
              SwingPresentationSite(canvas),
              _ => (),
              (_, _, _) => image,
              rasterCaches.surfaceText,
              rasterCaches.backendCaches,
              () => None
            )
          )
          surface.pixels.fillPixelRect(x, y, w, h, color)
          surface.flush()
      }
      SwingWindow.awtImage(image).getRGB(0, 0, 100, 60, null, 0, 100).map(_ & 0xffffff)

    def frame(): Unit = frameWith(caches)

    /** A frame drawn with `frameCaches`, as the render benchmark's cold frames are: new caches, the same window. */
    def frameWith(frameCaches: RenderCaches): Unit =
      val surface = factory.create(request(frameCaches))
      surface.pixels.fillPixelRect(0, 0, 20, 20, red)
      surface.flush()

  "SkiaLayerSurfaceFactory" should "publish each frame as a picture to the window's host and attach the host once" in {
    val host   = new FakeHost
    val builds = new AtomicInteger(0)
    val harness = new Harness(_ =>
      builds.incrementAndGet(); host
    )
    harness.frame()
    harness.frame()
    harness.frame()
    host.published.get shouldBe 3
    builds.get shouldBe 1
    harness.attached.get should have size 1
    harness.attached.get.head shouldBe theSameInstanceAs(host)
    harness.shown.get shouldBe empty
  }

  it should "keep one host for a window whatever caches its frames come with" in {
    val host   = new FakeHost
    val builds = new AtomicInteger(0)
    val harness = new Harness(_ =>
      builds.incrementAndGet(); host
    )
    List.fill(5)(TestMeasure.renderCaches()).foreach(harness.frameWith)
    builds.get shouldBe 1
    harness.attached.get should have size 1
    host.published.get shouldBe 5
  }

  it should "not try to build a layer that failed again because the caches changed" in {
    val builds = new AtomicInteger(0)
    val harness = new Harness(_ =>
      builds.incrementAndGet(); throw new IllegalStateException("no GL context")
    )
    List.fill(3)(TestMeasure.renderCaches()).foreach(harness.frameWith)
    builds.get shouldBe 1
    harness.shown.get should have size 3
  }

  it should "fall back to the Skia raster, and show frames, when the layer cannot be created" in {
    val builds = new AtomicInteger(0)
    val harness = new Harness(_ =>
      builds.incrementAndGet(); throw new IllegalStateException("no GL context")
    )
    harness.frame()
    harness.frame()
    harness.shown.get should have size 2
    harness.attached.get shouldBe empty
    builds.get shouldBe 1
  }

  it should "draw with the fallback factory it was given, and attach no layer, when the layer cannot be created" in {
    val created = new AtomicInteger(0)
    val counting: FrameSurfaceFactory = request =>
      created.incrementAndGet()
      SkiaRasterSurfaceFactory.create(request)
    val harness = new Harness(_ => throw new IllegalStateException("no GL context"), counting)
    harness.frame()
    harness.frame()
    harness.frame()
    created.get shouldBe 3
    harness.shown.get should have size 3
    harness.attached.get shouldBe empty
  }

  "LayerFrames" should "read the frame form from the property, and draw images when it says nothing usable" in {
    LayerFrames.parse(Some("image")) shouldBe LayerFrames.Image
    LayerFrames.parse(Some(" IMAGE ")) shouldBe LayerFrames.Image
    LayerFrames.parse(Some("picture")) shouldBe LayerFrames.Picture
    LayerFrames.parse(Some(" Picture ")) shouldBe LayerFrames.Picture
    LayerFrames.parse(Some("raster")) shouldBe LayerFrames.Image
    LayerFrames.parse(Some("")) shouldBe LayerFrames.Image
    LayerFrames.parse(None) shouldBe LayerFrames.Image
  }

  "SkiaLayerSurfaceFactory in image mode" should "publish each frame as an image of the window's device size, not a picture" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frame()
    harness.frame()
    host.pictures.get shouldBe empty
    host.images.get should have size 2
    host.images.get.foreach { image =>
      image.getWidth shouldBe 100
      image.getHeight shouldBe 60
    }
    harness.attached.get should have size 1
    harness.shown.get shouldBe empty
  }

  it should "publish an image holding what the frame painted, still readable after the frame ended" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frame()
    val bitmap = Bitmap.Companion.makeFromImage(host.images.get.head)
    bitmap.getColor(5, 5) shouldBe 0xffc81e1e
  }

  it should "give each frame an image of its own, so a later frame cannot change an earlier one" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frame()
    harness.frame()
    val List(second, first) = host.images.get
    first should not be theSameInstanceAs(second)
    Bitmap.Companion.makeFromImage(first).getColor(5, 5) shouldBe 0xffc81e1e
  }

  private val blue = RenderColor.fromRgba(30, 30, 200)

  private def pixelsOf(image: Image): Array[Int] =
    val bitmap = Bitmap.Companion.makeFromImage(image)
    Array.tabulate(100 * 60)(index => bitmap.getColor(index % 100, index / 100) & 0xffffff)

  it should "start a frame from the pixels the last one left, as the raster arm does" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frameOf((0, 0, 20, 20), red)
    harness.frameOf((40, 0, 20, 20), blue)
    val bitmap = Bitmap.Companion.makeFromImage(host.images.get.head)
    bitmap.getColor(5, 5) shouldBe 0xffc81e1e
    bitmap.getColor(45, 5) shouldBe 0xff1e1ec8
  }

  it should "show the same pixels as the raster arm after the same frames" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    val frames  = List(((0, 0, 20, 20), red), ((40, 0, 20, 20), blue), ((10, 30, 50, 10), red))
    frames.foreach { case (rect, color) => harness.frameOf(rect, color) }
    pixelsOf(host.images.get.head) shouldBe harness.rasterPixels(frames)
  }

  it should "leave an earlier frame's image as it was when a later frame paints over the surface" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frameOf((0, 0, 20, 20), red)
    harness.frameOf((40, 0, 20, 20), blue)
    val List(_, first) = host.images.get
    Bitmap.Companion.makeFromImage(first).getColor(45, 5) shouldBe 0
  }

  it should "offer the renderer the same content key from one frame to the next, so it may skip what is unchanged" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    val first   = harness.contentKey()
    first should not be empty
    harness.contentKey() shouldBe first
  }

  it should "offer no content key when the content does not persist, as the surface is closed once shown (#2881)" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.contentKey(contentPersists = false) shouldBe None
  }

  it should "paint every frame on a surface of its own when the content does not persist" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frameOf((0, 0, 20, 20), red, contentPersists = false)
    harness.frameOf((40, 0, 20, 20), blue, contentPersists = false)
    Bitmap.Companion.makeFromImage(host.images.get.head).getColor(5, 5) shouldBe 0
  }

  it should "start from a blank surface when the device scale changes, and paint at the new scale" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frameOf((0, 0, 20, 20), red)
    harness.frameOf((40, 0, 20, 20), blue, scale = 2.0)
    val bitmap = Bitmap.Companion.makeFromImage(host.images.get.head)
    bitmap.getWidth shouldBe 200
    bitmap.getHeight shouldBe 120
    bitmap.getColor(5, 5) shouldBe 0
    bitmap.getColor(85, 5) shouldBe 0xff1e1ec8
    bitmap.getColor(125, 5) shouldBe 0
    harness.frameOf((0, 0, 20, 20), red, scale = 2.0)
    val again = Bitmap.Companion.makeFromImage(host.images.get.head)
    again.getColor(5, 5) shouldBe 0xffc81e1e
    again.getColor(85, 5) shouldBe 0xff1e1ec8
  }

  it should "start from a blank surface when the window changes size" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frameOf((0, 0, 20, 20), red)
    harness.canvas.setSize(120, 60)
    harness.frameOf((40, 0, 20, 20), blue)
    val bitmap = Bitmap.Companion.makeFromImage(host.images.get.head)
    bitmap.getWidth shouldBe 120
    bitmap.getColor(5, 5) shouldBe 0
    bitmap.getColor(45, 5) shouldBe 0xff1e1ec8
  }

  "SkiaRasterSurfaceFactory" should "paint with the Skia raster surface" in {
    val harness =
      new Harness(_ => throw new IllegalStateException("no GL context"), SkiaRasterSurfaceFactory)
    harness.frame()
    harness.shown.get should have size 1
    SkiaRasterSurfaceFactory.create(harness.rawRequest) match
      case _: SkiaRenderSurface => succeed
      case other                => fail(s"expected a Skia surface, got ${other.getClass.getName}")
  }

  it should "report a raster it cannot make as SkiaRasterUnavailable, naming the device size and the cause" in {
    val harness  = new Harness(_ => new FakeHost)
    val cause    = new IllegalStateException("no image to paint into")
    val request  = harness.rawRequest.copy(acquireImage = (_, _, _) => throw cause)
    val geometry = request.geometry

    val unavailable = intercept[SkiaRasterUnavailable](SkiaRasterSurfaceFactory.create(request))

    unavailable.widthPx shouldBe geometry.deviceWidthPx
    unavailable.heightPx shouldBe geometry.deviceHeightPx
    unavailable.getCause shouldBe cause
    unavailable.getMessage should include(s"${geometry.deviceWidthPx}x${geometry.deviceHeightPx}")
    unavailable.getMessage should include("no image to paint into")
  }

  it should "not paint with another surface when the raster cannot be made" in {
    val harness = new Harness(_ => throw new IllegalStateException("no GL context"), SkiaRasterSurfaceFactory)
    val failing = harness.rawRequest.copy(acquireImage = (_, _, _) => throw new IllegalStateException("no image"))

    an[SkiaRasterUnavailable] should be thrownBy harness.factory.create(failing)
    harness.shown.get shouldBe empty
  }

  it should "keep its text caches in the owner's backend slot" in {
    val harness = new Harness(_ => new FakeHost)
    harness.frame()
    SkiaTextCaches.heldBy(harness.caches.backendCaches) shouldBe true
  }

  "A layer's image frames" should "not copy the whole surface after a typing frame whose clear leaves tall columns (#2489)" in {
    // The frame's clear covers everything the plan keeps nothing of, here the columns either side of the text rows,
    // as tall as the window; banded by rows, they reached every row and the copy was the whole surface.
    val canvas = new JPanel
    canvas.setSize(100, 60)
    val caches   = TestMeasure.renderCaches()
    val factory  = new LayerSurfaceFactory(_ => new FakeHost, SkiaRasterSurfaceFactory, LayerFrames.Image)
    val row      = PixelRect(12, 20, 76, 10)
    val reported = new AtomicReference(Option.empty[List[PixelRect]])
    def frame(paint: com.serenity.ui.renderer.RenderSurface => Unit): Unit =
      val surface = factory.create(
        FrameSurfaceRequest(
          CellMetrics(8, 16, 12),
          AwtFonts.spec(new Font(Font.MONOSPACED, Font.PLAIN, 12)),
          SwingCanvasGeometry.of(canvas),
          SwingPresentationSite(canvas),
          _ => (),
          FrameImage(_, _, _),
          caches.surfaceText,
          caches.backendCaches,
          () => reported.get()
        )
      )
      paint(surface)
      surface.flush()
    frame(_.pixels.fillPixelRect(0, 0, 100, 60, blue))
    reported.set(Some(List(row)))
    (1 to 3).foreach { _ =>
      frame { surface =>
        surface.clearViewportExcept(blue, List(PixelRect(12, 0, 76, 20), PixelRect(12, 30, 76, 30)))
        surface.pixels.fillPixelRect(row.xPx, row.yPx, row.widthPx, row.heightPx, red)
      }
    }
    frame(_ => ())
    val copied = caches.backendCaches.getOrCreate(LayerSurfaceFactory.LayerImageKey)(new LayerImageFrames).copiedPixels
    copied should be < 100L * 60 / 2
  }

  "SkiaLayerSurfaceFactory between frames" should "make the window's second surface, so the next frame copies nothing" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frameOf((0, 0, 20, 20), red)
    harness.factory.betweenFrames(harness.caches.backendCaches)
    harness.frameOf((40, 0, 20, 20), blue)
    val kept = harness.caches.backendCaches.getOrCreate(LayerSurfaceFactory.LayerImageKey)(new LayerImageFrames)
    kept.copiedPixels shouldBe 0L
  }

  it should "leave the frames showing exactly what they show without it" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    val frames  = List(((0, 0, 20, 20), red), ((40, 0, 20, 20), blue), ((10, 30, 50, 10), red))
    frames.zipWithIndex.foreach {
      case ((rect, color), index) =>
        harness.frameOf(rect, color)
        if index == 0 then harness.factory.betweenFrames(harness.caches.backendCaches)
    }
    pixelsOf(host.images.get.head) shouldBe harness.rasterPixels(frames)
  }

  it should "show nothing itself" in {
    val host    = new FakeHost
    val harness = new Harness(_ => host, frames = LayerFrames.Image)
    harness.frameOf((0, 0, 20, 20), red)
    harness.factory.betweenFrames(harness.caches.backendCaches)
    (host.images.get.size, harness.shown.get.size) shouldBe ((1, 0))
  }

  it should "do nothing for a window that draws pictures, or has drawn no frame yet" in {
    val pictures = new Harness(_ => new FakeHost)
    pictures.frame()
    pictures.factory.betweenFrames(pictures.caches.backendCaches)
    val unshown = new Harness(_ => new FakeHost, frames = LayerFrames.Image)
    unshown.factory.betweenFrames(unshown.caches.backendCaches)
    (
      pictures.caches.backendCaches.holds(LayerSurfaceFactory.LayerImageKey),
      unshown.caches.backendCaches.holds(LayerSurfaceFactory.LayerImageKey)
    ) shouldBe ((false, false))
  }
