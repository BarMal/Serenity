package com.serenity.app

import java.awt.GraphicsEnvironment
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.DurationInt

import cats.effect.std.Dispatcher
import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO}
import com.serenity.config.AppConfig
import com.serenity.diagnostics.FrameTimings
import com.serenity.testkit.DisplayExclusive
import com.serenity.ui.renderer.{FrameSurfaceFactory, FrameSurfaceRequest, PresentationSite, RenderSurface}
import com.serenity.ui.sdl.SdlError
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import com.serenity.ui.terminal.{SwingWindow, SwingWindowHost}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GuiWindowSelectionSpec extends AnyFlatSpec with Matchers:

  private val opening = GuiWindowSelection.Opening(
    SwingWindow.DefaultMetrics,
    SwingWindow.DefaultMetrics,
    AppConfig.conventional,
    _ => FrameTimings(),
    "selection spec",
    _ => IO.unit,
    _ => (),
    () => SkiaRasterSurfaceFactory
  )

  /** A factory whose `prepare` hands the site it was asked about to `prepared`. */
  private def preparingInto(prepared: PresentationSite => Unit): FrameSurfaceFactory = new FrameSurfaceFactory:
    def create(request: FrameSurfaceRequest): RenderSurface = SkiaRasterSurfaceFactory.create(request)
    override def prepare(site: PresentationSite): Unit      = prepared(site)

  private def iconsWanted(choice: WindowHostChoice, windowed: Boolean): Boolean =
    IO.ref(false)
      .flatMap(asked => GuiWindowSelection.prepare(choice, windowed, asked.set(true), IO.unit) >> asked.get)
      .unsafeRunSync()

  private def sdlWanted(choice: WindowHostChoice, windowed: Boolean): Boolean =
    IO.ref(false)
      .flatMap(asked => GuiWindowSelection.prepare(choice, windowed, IO.unit, asked.set(true)) >> asked.get)
      .unsafeRunSync()

  "Preparing for a window" should "start on the Swing frame's icons only for a Swing window" in {
    iconsWanted(WindowHostChoice.Swing, windowed = true) shouldBe true
    iconsWanted(WindowHostChoice.Swing, windowed = false) shouldBe false
    iconsWanted(WindowHostChoice.Sdl3, windowed = true) shouldBe false
  }

  it should "start loading SDL's library only for an SDL window, since it needs nothing start-up reads first" in {
    sdlWanted(WindowHostChoice.Sdl3, windowed = true) shouldBe true
    sdlWanted(WindowHostChoice.Sdl3, windowed = false) shouldBe false
    sdlWanted(WindowHostChoice.Swing, windowed = true) shouldBe false
  }

  "Loading SDL's library ahead" should "return at once, leaving the load running beside start-up" in {
    val loadHeld = java.util.concurrent.CountDownLatch(1)
    try SdlLibraryAhead.start(loadHeld.await()).timeout(10.seconds).unsafeRunSync()
    finally loadHeld.countDown()
  }

  "Choosing the SDL window" should "fail with SDL's reason when it cannot be opened, rather than show the Swing one" in {
    val missing = SdlError.LibraryUnavailable(List("Cannot open library: libSDL3.so.0"))
    val built   = new AtomicInteger(0)
    val counted = opening.copy(surfaces = () =>
      built.incrementAndGet(); SkiaRasterSurfaceFactory)
    val failure = GuiWindowSelection
      .open(WindowHostRequest(WindowHostChoice.Sdl3, named = true), counted, () => Left(missing))
      .use(IO.pure)
      .attempt
      .unsafeRunSync()
    failure.left.map(_.getMessage) shouldBe Left(
      "the SDL3 window could not be opened: libSDL3 did not load (Cannot open library: libSDL3.so.0)"
    )
    withClue("the Swing window's surfaces were built for SDL: ")(built.get shouldBe 0)
  }

  private val swingTimings = FrameTimings(backend = "skia")
  private val sdlTimings   = FrameTimings(backend = "sdl3")

  private val timedPerHost = opening.copy(frameTimings = {
    case WindowHostChoice.Swing => swingTimings
    case WindowHostChoice.Sdl3  => sdlTimings
  })

  "SDL's window as the platform's default" should "give way to Swing's when it cannot be opened, and say why" in {
    assume(!GraphicsEnvironment.isHeadless, "A Swing window needs a display")
    val missing = SdlError.LibraryUnavailable(List("Cannot open library: libSDL3.so.0"))
    DisplayExclusive:
      GuiWindowSelection
        .open(WindowHostRequest(WindowHostChoice.Sdl3, named = false), timedPerHost, () => Left(missing))
        .use(opened => IO((opened.window.host, opened.notice, opened.frameTimings)))
        .unsafeRunSync() match
        case (_: SwingWindowHost, notice, timings) =>
          withClue("frames are timed as the window that opened: ")(timings should be theSameInstanceAs swingTimings)
          notice shouldBe Some(
            "Serenity opened its Swing window because the SDL window could not open: libSDL3 did not load " +
              "(Cannot open library: libSDL3.so.0). Start with --window-host=swing to skip trying SDL."
          )
        case other => fail(s"expected the Swing window, got $other")
  }

  "Choosing the Swing window" should "open it without loading SDL" in {
    assume(!GraphicsEnvironment.isHeadless, "A Swing window needs a display")
    DisplayExclusive:
      GuiWindowSelection
        .open(WindowHostRequest(WindowHostChoice.Swing, named = false), opening, () => fail("SDL was loaded"))
        .use(opened => IO((opened.window.host, opened.window.painter, opened.notice)))
        .unsafeRunSync() match
        case (host: SwingWindowHost, TargetFramePainter(target, surfaces), notice) =>
          target should be theSameInstanceAs host.target
          surfaces should be theSameInstanceAs SkiaRasterSurfaceFactory
          notice shouldBe None
        case other => fail(s"expected the Swing window, got $other")
  }

  it should "have its surface prepared beside the rest of start-up" in {
    assume(!GraphicsEnvironment.isHeadless, "A Swing window needs a display")
    DisplayExclusive:
      val prepared =
        for
          dispatcher <- Dispatcher.sequential[IO]
          site       <- Deferred[IO, PresentationSite].toResource
          preparing = opening.copy(surfaces =
            () => preparingInto(asked => dispatcher.unsafeRunSync(site.complete(asked).void))
          )
          _ <- GuiWindowSelection.open(
            WindowHostRequest(WindowHostChoice.Swing, named = false),
            preparing,
            () => fail("SDL was loaded")
          )
          shown <- site.get.timeout(30.seconds).toResource
        yield shown
      noException should be thrownBy prepared.use_.unsafeRunSync()
  }
