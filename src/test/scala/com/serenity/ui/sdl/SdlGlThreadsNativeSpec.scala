package com.serenity.ui.sdl

import java.util.concurrent.Executors

import scala.concurrent.ExecutionContext
import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.serenity.testkit.SdlNativeTest
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The render-thread plan's first gate (#2380): a context SDL makes on the thread that owns the window is handed to a
  * second thread, which draws, reads back and swaps there while the first goes on taking events. If a driver cannot do
  * that, the plan keeps that driver on one thread. Run with `sbt sdlNativeTest`; see [[SdlGlWindowSpec]].
  */
@DoNotDiscover
class SdlGlThreadsNativeSpec extends AnyFlatSpec with Matchers:

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  private val Frames = 60

  private def thread(name: String): Resource[IO, ExecutionContext] =
    Resource
      .make(IO(Executors.newSingleThreadExecutor { task =>
        val made = Thread(task, name)
        made.setDaemon(true)
        made
      }))(pool => IO(pool.shutdown()))
      .map(ExecutionContext.fromExecutor)

  /** Runs `call` when the step runs, so on the thread the step is shifted to. */
  private def orFail[A](step: String)(call: => Either[SdlError, A]): IO[A] =
    IO(call).flatMap(result => IO.fromEither(result.leftMap(error => new AssertionError(s"$step: ${error.describe}"))))

  final private case class Drawn(pixel: Vector[Int], swaps: Int)

  /** Opens the window and its context on `events`, draws on `gl`, and closes it all again on `events`. */
  private def handedOver(driver: String): Drawn =
    (thread("serenity-sdl"), thread("serenity-gl")).tupled
      .use { (events, gl) =>
        val flags = SdlLayouts.WindowOpenGl | SdlLayouts.WindowResizable | SdlLayouts.WindowHighPixelDensity
        val opened = (for
          _       <- orFail("init")(sdl.init(Some(driver)))
          _       <- orFail("attributes")(SdlGlWindow.requestContext(sdl))
          window  <- orFail("window")(sdl.createWindow("gl threads spec", 96, 64, flags))
          context <- orFail("context")(sdl.glCreateContext(window))
          _       <- orFail("release on the window's thread")(sdl.glReleaseCurrent(window))
        yield (window, context)).evalOn(events)

        def draw(window: SdlWindow, context: SdlGlContext): IO[(Vector[Int], Int)] =
          (for
            _     <- orFail("current on the GL thread")(sdl.glMakeCurrent(window, context))
            calls <- orFail("GL calls")(GlCalls.load(sdl))
            pixel <- IO { calls.clear(0.0f, 1.0f, 0.0f, 1.0f); new GlProbe(sdl).pixel(10, 10) }
            swaps <- (1 to Frames).toList.traverse(frame =>
              IO(calls.clear(frame.toFloat / Frames, 0.0f, 0.0f, 1.0f)) *> orFail(s"swap $frame")(
                sdl.glSwapWindow(window)
              )
            )
            _ <- orFail("release on the GL thread")(sdl.glReleaseCurrent(window))
          yield (pixel, swaps.size)).evalOn(gl)

        def pollUntil(done: IO[Boolean]): IO[Unit] =
          done.ifM(IO.unit, orFail("poll")(sdl.pollEvent()) *> IO.cede *> pollUntil(done)).evalOn(events)

        def close(window: SdlWindow, context: SdlGlContext): IO[Unit] =
          IO { sdl.glDestroyContext(context); sdl.destroyWindow(window); sdl.quit() }.evalOn(events)

        opened.flatMap { (window, context) =>
          IO.ref(false)
            .flatMap(finished =>
              (draw(window, context).guarantee(finished.set(true)), pollUntil(finished.get)).parTupled
            )
            .map { case ((pixel, swaps), _) => Drawn(pixel, swaps) }
            .guarantee(close(window, context))
        }
      }
      .timeout(60.seconds)
      .unsafeRunSync()

  "A GL context made on the window's thread" should "clear, read back and swap on another thread, offscreen" taggedAs SdlNativeTest in {
    val drawn = handedOver("offscreen")
    drawn.pixel shouldBe Vector(0, 255, 0, 255)
    drawn.swaps shouldBe Frames
  }

  it should "do the same on a Wayland compositor while the window's thread takes events" taggedAs SdlNativeTest in {
    assume(sys.env.contains("WAYLAND_DISPLAY"), "no Wayland compositor to open a window on")
    val drawn = handedOver("wayland")
    drawn.pixel shouldBe Vector(0, 255, 0, 255)
    drawn.swaps shouldBe Frames
  }
