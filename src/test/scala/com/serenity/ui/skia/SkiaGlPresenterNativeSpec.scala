package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import com.serenity.state.models.CaretStyle
import com.serenity.testkit.{SdlNativeTest, TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{BackendCaches, CaretPaint, DevicePixels, RenderSurface, ScreenIdentity, ThumbPaint}
import com.serenity.ui.sdl.{GlProbe, RenderThreading, Sdl, SdlError, SdlEvent, SdlGlWindow}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The presenter on a GL window on the `offscreen` driver (Mesa's software GL), through `sbt sdlNativeTest`. The
  * window's framebuffer is read just before each swap, since a swap leaves it undefined.
  */
@DoNotDiscover
class SkiaGlPresenterNativeSpec extends AnyFlatSpec with Matchers with SkiaGlWindowFixture:

  private val red   = RenderColor.fromArgb(0xffff0000)
  private val green = RenderColor.fromArgb(0xff00ff00)
  private val blue  = RenderColor.fromArgb(0xff0000ff)

  private val Red   = Vector(255, 0, 0, 255)
  private val Green = Vector(0, 255, 0, 255)
  private val Blue  = Vector(0, 0, 255, 255)

  private val Width  = 96
  private val Height = 64

  private val settings =
    GlFrameSettings(
      CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10),
      TestFontSpecs.logical("Monospaced", 12),
      Width,
      Height,
      1.0,
      TestMeasure.renderCaches().surfaceText,
      new BackendCaches,
      ScreenIdentity(new Object)
    )

  private def fill(x: Int, y: Int, color: RenderColor)(surface: RenderSurface): Unit =
    surface.pixels.fillPixelRect(x, y, 20, 20, color)

  /** What the window's framebuffer holds at each point (from the top left), read before each swap, in swap order. */
  final private class Shown(points: List[(Int, Int)]):
    private val seen = new ConcurrentLinkedQueue[List[Vector[Int]]]()

    def read(sdl: Sdl): Unit =
      val probe = new GlProbe(sdl)
      val _     = seen.add(points.map((x, y) => probe.pixel(x, Height - 1 - y)))

    def swaps: List[List[Vector[Int]]] = seen.asScala.toList

  private def withPresenter[A](points: List[(Int, Int)])(use: (SdlGlWindow, SkiaGlPresenter, Shown) => A): A =
    val shown = new Shown(points)
    onWindow { window =>
      SkiaGlPresenter.open(window, shown.read).use {
        case Right(presenter) => IO(use(window, presenter, shown))
        case Left(error)      => IO.raiseError(new AssertionError(s"no presenter: ${error.describe}"))
      }
    }

  private def await[A](future: scala.concurrent.Future[A]): A = Await.result(future, 10.seconds)

  /** The size the window reports once SDL's resize event has reached it. */
  private def awaitResize(window: SdlGlWindow): IO[(Int, Int)] =
    window.takeResize
      .flatMap {
        case Some(size) => IO.pure(size)
        case None       => IO.sleep(20.millis) *> awaitResize(window)
      }
      .timeout(10.seconds)

  "A presenter" should "show the persistent frame on the window" taggedAs SdlNativeTest in {
    val swaps = withPresenter(List((5, 5))) { (_, presenter, shown) =>
      await(presenter.draw(settings)(fill(0, 0, red))) shouldBe Right(())
      presenter.requestPresent()
      await(presenter.drained())
      shown.swaps
    }
    swaps shouldBe List(List(Red))
  }

  it should "keep the frame at the window's top left, and carry its edges into pixels it leaves over" taggedAs SdlNativeTest in {
    val smaller = settings.copy(
      logicalWidthPx = Width - 1,
      logicalHeightPx = Height - 1,
      window = Some(DevicePixels(Width, Height))
    )
    val swaps = withPresenter(List((5, 0), (5, 1), (Width - 1, 30), (5, Height - 1), (Width - 1, Height - 1))) {
      (_, presenter, shown) =>
        await(presenter.draw(smaller) { surface =>
          surface.pixels.fillPixelRect(0, 0, Width, Height, green)
          surface.pixels.fillPixelRect(0, 0, Width, 1, red)
        }) shouldBe Right(())
        presenter.requestPresent()
        await(presenter.drained())
        shown.swaps
    }
    swaps shouldBe List(List(Red, Green, Green, Green, Green))
  }

  // SDL's offscreen driver keeps the framebuffer at the size the window was made with, so the window is first made to
  // report a size smaller than it and then grown back to it, as a compositor grows a window between two drawn frames.
  it should "show the last frame at the window's top left when the window grew after it was drawn" taggedAs SdlNativeTest in {
    val before = settings.copy(
      logicalWidthPx = Width - 1,
      logicalHeightPx = Height - 1,
      window = Some(DevicePixels(Width - 1, Height - 1))
    )
    val (grown, swaps) =
      withPresenter(List((5, 0), (5, 1), (Width - 1, 30), (5, Height - 1), (Width - 1, Height - 1))) {
        (window, presenter, shown) =>
          await(window.onSdlThread(owner => owner.setWindowSize(window.handle, Width - 1, Height - 1)).unsafeToFuture())
          val _ = await(awaitResize(window).unsafeToFuture())
          await(presenter.draw(before) { surface =>
            surface.pixels.fillPixelRect(0, 0, Width, Height, green)
            surface.pixels.fillPixelRect(0, 0, Width, 1, red)
          }) shouldBe Right(())
          presenter.requestPresent()
          await(presenter.drained())
          await(window.onSdlThread(owner => owner.setWindowSize(window.handle, Width, Height)).unsafeToFuture())
          val grown = await(awaitResize(window).unsafeToFuture())
          presenter.showCarets(Nil)
          await(presenter.drained())
          (grown, shown.swaps)
      }
    grown shouldBe ((Width, Height))
    swaps.lastOption shouldBe Some(List(Red, Green, Green, Green, Green))
  }

  it should "clear what a window more than twice its frame's size has left over to the page" taggedAs SdlNativeTest in {
    val (frameWidth, frameHeight) = (40, 30)
    val small = settings.copy(
      logicalWidthPx = frameWidth,
      logicalHeightPx = frameHeight,
      window = Some(DevicePixels(frameWidth, frameHeight)),
      page = blue
    )
    val swaps =
      withPresenter(List((5, 5), (Width - 1, 5), (5, Height - 1), (50, 40), (Width - 1, Height - 1))) {
        (window, presenter, shown) =>
          await(presenter.draw(settings)(surface => surface.pixels.fillPixelRect(0, 0, Width, Height, red))) shouldBe
            Right(())
          presenter.requestPresent()
          await(presenter.drained())
          await(
            window.onSdlThread(owner => owner.setWindowSize(window.handle, frameWidth, frameHeight)).unsafeToFuture()
          )
          val _ = await(awaitResize(window).unsafeToFuture())
          await(
            presenter.draw(small)(surface => surface.pixels.fillPixelRect(0, 0, frameWidth, frameHeight, green))
          ) shouldBe
            Right(())
          presenter.requestPresent()
          await(presenter.drained())
          await(window.onSdlThread(owner => owner.setWindowSize(window.handle, Width, Height)).unsafeToFuture())
          val _ = await(awaitResize(window).unsafeToFuture())
          presenter.showCarets(Nil)
          await(presenter.drained())
          shown.swaps
      }
    swaps.lastOption shouldBe Some(List(Green, Blue, Blue, Blue, Blue))
  }

  it should "fill carets over the frame without putting them in the persistent frame" taggedAs SdlNativeTest in {
    val (swaps, persistent) = withPresenter(List((5, 5), (41, 2))) { (_, presenter, shown) =>
      await(presenter.draw(settings)(fill(0, 0, red))) shouldBe Right(())
      presenter.showCarets(List(CaretPaint(PixelRect(40, 0, 4, 10), blue)))
      await(presenter.drained())
      (shown.swaps, await(presenter.withTargets(_.map(made => pixelAt(made.offscreen, 41, 2)))))
    }
    swaps shouldBe List(List(Red, Blue))
    persistent should not be Some(0xff0000ff)
  }

  it should "draw a styled caret with its style, as the Swing window does" taggedAs SdlNativeTest in {
    val underlined = CaretPaint.styled(PixelRect(40, 0, 2, 10), blue, CaretStyle(underline = true))
    val rule       = (underlined.rect.xPx, underlined.rect.yPx + underlined.rect.heightPx - 1)
    val swaps = withPresenter(List(rule)) { (_, presenter, shown) =>
      await(presenter.draw(settings)(fill(0, 0, red))) shouldBe Right(())
      presenter.showCarets(List(underlined))
      await(presenter.drained())
      shown.swaps
    }
    underlined.rect.widthPx should be > 2
    swaps shouldBe List(List(Blue))
  }

  it should "fill scrollbar thumbs over the frame, beneath the carets, on the device pixels a frame's fill covers" taggedAs SdlNativeTest in {
    val thumb = ThumbPaint(PixelRect(60, 10, 6, 30), green)
    val (swaps, persistent) = withPresenter(List((62, 20), (59, 20), (66, 20), (62, 9), (62, 40), (62, 30))) {
      (_, presenter, shown) =>
        await(presenter.draw(settings)(surface => surface.pixels.fillPixelRect(0, 0, Width, Height, red))) shouldBe
          Right(())
        presenter.showOverlay(List(thumb), List(CaretPaint(PixelRect(60, 28, 6, 4), blue)))
        await(presenter.drained())
        (shown.swaps, await(presenter.withTargets(_.map(made => pixelAt(made.offscreen, 62, 20)))))
    }
    swaps shouldBe List(List(Green, Red, Red, Red, Red, Blue))
    persistent shouldBe Some(0xffff0000)
  }

  it should "show the whole persistent frame at every swap, since the back buffer is undefined" taggedAs SdlNativeTest in {
    val swaps = withPresenter(List((5, 5))) { (_, presenter, shown) =>
      await(presenter.draw(settings)(fill(0, 0, red))) shouldBe Right(())
      presenter.requestPresent()
      await(presenter.drained())
      presenter.requestPresent()
      await(presenter.drained())
      shown.swaps
    }
    swaps shouldBe List(List(Red), List(Red))
  }

  it should "draw every frame it is given, in order, and present once for a run of requests" taggedAs SdlNativeTest in {
    val (order, swaps, presented) = withPresenter(List((5, 5), (25, 5), (45, 5))) { (_, presenter, shown) =>
      val blocked = new CountDownLatch(1)
      val running = new CountDownLatch(1)
      val holding = presenter.draw(settings) { _ =>
        running.countDown()
        val _ = blocked.await(10, TimeUnit.SECONDS)
      }
      running.await(10, TimeUnit.SECONDS) shouldBe true
      val order = new ConcurrentLinkedQueue[Int]()
      def frame(index: Int, x: Int, color: RenderColor)(surface: RenderSurface): Unit =
        val _ = order.add(index)
        fill(x, 0, color)(surface)
      val drawn = List(
        presenter.draw(settings)(frame(1, 0, red)),
        { presenter.requestPresent(); presenter.draw(settings)(frame(2, 20, green)) },
        { presenter.requestPresent(); presenter.draw(settings)(frame(3, 40, blue)) }
      )
      presenter.requestPresent()
      blocked.countDown()
      await(holding)
      drawn.foreach(await)
      await(presenter.drained())
      (order.asScala.toList, shown.swaps, presenter.presentedFrames)
    }
    order shouldBe List(1, 2, 3)
    presented shouldBe 1
    swaps shouldBe List(List(Red, Green, Blue))
  }

  it should "let its window take events while a frame is being drawn" taggedAs SdlNativeTest in {
    val taken = withPresenter(Nil) { (window, presenter, _) =>
      val blocked = new CountDownLatch(1)
      val running = new CountDownLatch(1)
      val holding = presenter.draw(settings) { _ =>
        running.countDown()
        val _ = blocked.await(10, TimeUnit.SECONDS)
      }
      running.await(10, TimeUnit.SECONDS) shouldBe true
      val key =
        try
          (window.pushKey(down = true, key = 0x61, modifiers = 0) *>
            window.events
              .collectFirst { case SdlEvent.Stamped(key: SdlEvent.Key, _) => key }
              .compile
              .lastOrError
              .timeout(5.seconds)).attempt.unsafeRunSync()
        finally blocked.countDown()
      await(holding)
      key.map(_.key)
    }
    taken shouldBe Right(0x61)
  }

  it should "keep drawing and swapping while its window is resized again and again, and show the last size, on Wayland" taggedAs SdlNativeTest in {
    assume(sys.env.contains("WAYLAND_DISPLAY"), "no Wayland compositor to resize a window on")
    val (finalWidth, finalHeight)      = (180, 120)
    val sizes                          = Vector.tabulate(40)(step => (100 + (step % 5) * 30, 80 + (step % 3) * 25))
    val last                           = new java.util.concurrent.atomic.AtomicReference(Vector.empty[Int])
    def sized(width: Int, height: Int) = settings.copy(logicalWidthPx = width, logicalHeightPx = height)
    def fillAll(width: Int, height: Int)(surface: RenderSurface): Unit =
      surface.pixels.fillPixelRect(0, 0, width, height, red)
    val (drawn, shown) = onWindowOf(Width, Height, driver = "wayland") { window =>
      SkiaGlPresenter
        .open(window, sdl => last.set(new GlProbe(sdl).pixel(finalWidth - 2, finalHeight - 2)))
        .use {
          case Left(error) => IO.raiseError(new AssertionError(s"no presenter: ${error.describe}"))
          case Right(presenter) =>
            IO.blocking {
              val churned = sizes.map { (width, height) =>
                window.post(owner =>
                  val _ = owner.setWindowSize(window.handle, width, height)
                )
                val result = await(presenter.draw(sized(width, height))(fillAll(width, height)))
                presenter.requestPresent()
                result
              }
              window.post(owner =>
                val _ = owner.setWindowSize(window.handle, finalWidth, finalHeight)
              )
              def untilSized: IO[Unit] =
                window.pixelSize.flatMap(size =>
                  if size == (finalWidth, finalHeight) then IO.unit else IO.sleep(20.millis) *> untilSized
                )
              await(untilSized.timeout(10.seconds).unsafeToFuture())
              val settled = await(presenter.draw(sized(finalWidth, finalHeight))(fillAll(finalWidth, finalHeight)))
              presenter.requestPresent()
              await(presenter.drained())
              (churned :+ settled, last.get)
            }
        }
    }
    drawn.forall(_.isRight) shouldBe true
    shown shouldBe Red
  }

  it should "call back after each present" taggedAs SdlNativeTest in {
    val calls = withPresenter(Nil) { (_, presenter, _) =>
      val count = new AtomicInteger(0)
      presenter.onRendered(() => count.incrementAndGet(): Unit)
      await(presenter.draw(settings)(fill(0, 0, red))) shouldBe Right(())
      presenter.requestPresent()
      await(presenter.drained())
      presenter.requestPresent()
      await(presenter.drained())
      count.get
    }
    calls shouldBe 2
  }

  it should "swap nothing before any frame has been drawn" taggedAs SdlNativeTest in {
    val presented = withPresenter(Nil) { (_, presenter, _) =>
      presenter.requestPresent()
      await(presenter.drained())
      presenter.presentedFrames
    }
    presented shouldBe 0
  }

  // SDL's offscreen driver does not resize the framebuffer behind the window, so what the window shows after a resize
  // is left to a compositor; what the presenter owns, the persistent surface, is checked here.
  it should "draw the next frame in full, at the new size, after the window is resized" taggedAs SdlNativeTest in {
    val (resized, presented, pixels, sizes) = withPresenter(Nil) { (window, presenter, _) =>
      await(presenter.draw(settings)(fill(40, 0, red))) shouldBe Right(())
      presenter.requestPresent()
      await(presenter.drained())
      await(window.onSdlThread(owner => owner.setWindowSize(window.handle, 120, 80)).unsafeToFuture())
      val resized = Some(await(awaitResize(window).unsafeToFuture()))
      await(presenter.draw(settings.copy(logicalWidthPx = 120, logicalHeightPx = 80))(fill(0, 0, green))) shouldBe
        Right(())
      presenter.requestPresent()
      await(presenter.drained())
      val (pixels, sizes) = await(
        presenter.withTargets(
          _.map(made =>
            (
              (pixelAt(made.offscreen, 5, 5), pixelAt(made.offscreen, 45, 5)),
              (made.offscreen.getWidth, made.offscreen.getHeight, made.window.getWidth, made.window.getHeight)
            )
          ).get
        )
      )
      (resized, presenter.presentedFrames, pixels, sizes)
    }
    resized shouldBe Some((120, 80))
    presented shouldBe 2
    pixels shouldBe (0xff00ff00.toInt, 0)
    sizes shouldBe (120, 80, 120, 80)
  }

  it should "draw the next frame in full after a scale change at the same pixel size" taggedAs SdlNativeTest in {
    val swaps = withPresenter(List((5, 5), (45, 5))) { (_, presenter, shown) =>
      await(presenter.draw(settings)(fill(40, 0, red))) shouldBe Right(())
      presenter.requestPresent()
      await(presenter.drained())
      val doubled = settings.copy(logicalWidthPx = Width / 2, logicalHeightPx = Height / 2, deviceScale = 2.0)
      await(presenter.draw(doubled)(fill(0, 0, green))) shouldBe Right(())
      presenter.requestPresent()
      await(presenter.drained())
      shown.swaps
    }
    swaps(1).head shouldBe Green
    swaps(1)(1) should not be Red
  }

  "A released presenter" should "have closed its surfaces, and refuse a frame without touching GL" taggedAs SdlNativeTest in {
    val (made, refused, presented) = onWindow { window =>
      for
        kept <- SkiaGlPresenter.open(window).use {
          case Right(presenter) =>
            IO {
              await(presenter.draw(settings)(fill(0, 0, red))) shouldBe Right(())
              (presenter, await(presenter.withTargets(identity)))
            }
          case Left(error) => IO.raiseError(new AssertionError(s"no presenter: ${error.describe}"))
        }
        (presenter, made) = kept
        refused <- IO.fromFuture(IO(presenter.draw(settings)(fill(0, 0, blue))))
        _       <- IO(presenter.requestPresent())
        _       <- IO(presenter.showCarets(List(CaretPaint(PixelRect(0, 0, 4, 4), blue))))
        _       <- window.onSdlThread(_ => ())
      yield (made, refused, presenter.presentedFrames)
    }
    made.map(m => (m.offscreen.isClosed, m.window.isClosed)) shouldBe Some((true, true))
    refused.left.map(_.nonEmpty) shouldBe Left(true)
    presented shouldBe 0
  }

  it should "finish the frames queued before it was released, then leave no render thread behind" taggedAs SdlNativeTest in {
    val renderThreads =
      () => Thread.getAllStackTraces.keySet.asScala.count(thread => thread.getName == "serenity-gl" && thread.isAlive)
    def untilNone: IO[Int] =
      IO(renderThreads()).flatMap(count => if count == 0 then IO.pure(0) else IO.sleep(20.millis) *> untilNone)
    val (queued, refused, threadsLeft) = onWindow { window =>
      val blocked = new CountDownLatch(1)
      val running = new CountDownLatch(1)
      for
        // The presenter is held by a fiber until `letGo`, so it is released mid-frame, as a window closing would.
        handedOver <- Deferred[IO, Either[SdlError, SkiaGlPresenter]]
        letGo      <- Deferred[IO, Unit]
        holder     <- SkiaGlPresenter.open(window).use(opened => handedOver.complete(opened) *> letGo.get).start
        opened     <- handedOver.get
        presenter  <- IO.fromEither(opened.left.map(error => new AssertionError(s"no presenter: ${error.describe}")))
        holding = presenter.draw(settings) { _ =>
          running.countDown()
          val _ = blocked.await(10, TimeUnit.SECONDS)
        }
        _ <- IO.blocking(running.await(10, TimeUnit.SECONDS))
        behind = List(presenter.draw(settings)(fill(0, 0, red)), presenter.draw(settings)(fill(20, 0, green)))
        releasing <- (letGo.complete(()) *> holder.joinWithNever).start
        _         <- IO.sleep(50.millis) *> IO(blocked.countDown())
        _         <- releasing.joinWithNever.timeout(10.seconds)
        queued    <- (holding :: behind).traverse(future => IO.fromFuture(IO(future)))
        refused   <- IO.fromFuture(IO(presenter.draw(settings)(fill(0, 0, blue))))
        left      <- untilNone.timeoutTo(5.seconds, IO(renderThreads()))
      yield (queued, refused, left)
    }
    queued.forall(_.isRight) shouldBe true
    refused.isLeft shouldBe true
    threadsLeft shouldBe 0
  }

  "A presenter's frames" should "be drawn on a render thread of its own when the window asks for one" taggedAs SdlNativeTest in {
    drawnOn(RenderThreading.Choice.Forced(RenderThreading.Separate)) shouldBe ("serenity-gl", Red)
  }

  it should "be drawn on the window's own thread, and still shown, when the window shares it" taggedAs SdlNativeTest in {
    drawnOn(RenderThreading.Choice.Forced(RenderThreading.Shared)) shouldBe ("serenity-sdl", Red)
  }

  it should "be drawn where the window's renderer calls for when nothing forces it" taggedAs SdlNativeTest in {
    val (threading, renderer) = onWindowOf(Width, Height, threading = RenderThreading.Choice.ForRenderer) { window =>
      window.renderer.map(window.threading -> _)
    }
    withClue(s"renderer $renderer: ")(threading shouldBe RenderThreading.forRenderer(renderer))
    val expected = if threading == RenderThreading.Shared then "serenity-sdl" else "serenity-gl"
    drawnOn(RenderThreading.Choice.ForRenderer) shouldBe (expected, Red)
  }

  "A presenter on an X server" should "draw and show a frame through EGL, as it does on Wayland" taggedAs SdlNativeTest in {
    assume(sys.env.contains("DISPLAY"), "no X server to open a window on")
    assume(sdl.videoDrivers.contains("x11"), "this libSDL3 was built without X11")
    val shown = new Shown(List((5, 5)))
    val swaps = onWindowOf(Width, Height, driver = "x11") { window =>
      SkiaGlPresenter.open(window, shown.read).use {
        case Left(error) => IO.raiseError(new AssertionError(s"no presenter: ${error.describe}"))
        case Right(presenter) =>
          IO.blocking {
            await(presenter.draw(settings)(fill(0, 0, red))) shouldBe Right(())
            presenter.requestPresent()
            await(presenter.drained())
            shown.swaps
          }
      }
    }
    swaps shouldBe List(List(Red))
  }

  private def drawnOn(threading: RenderThreading.Choice): (String, Vector[Int]) =
    val shown = new Shown(List((5, 5)))
    onWindowOf(Width, Height, threading = threading) { window =>
      SkiaGlPresenter.open(window, shown.read).use {
        case Left(error) => IO.raiseError(new AssertionError(s"no presenter: ${error.describe}"))
        case Right(presenter) =>
          IO.blocking {
            val thread = new java.util.concurrent.atomic.AtomicReference("")
            await(presenter.draw(settings) { surface =>
              thread.set(Thread.currentThread.getName)
              fill(0, 0, red)(surface)
            }) shouldBe Right(())
            presenter.requestPresent()
            await(presenter.drained())
            (thread.get, shown.swaps.lastOption.flatMap(_.headOption).getOrElse(Vector.empty))
          }
      }
    }
