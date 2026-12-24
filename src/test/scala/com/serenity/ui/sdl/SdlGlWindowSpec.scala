package com.serenity.ui.sdl

import scala.concurrent.duration.*
import scala.sys.process.Process

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.testkit.SdlNativeTest
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The GL window host against the real library. On the `offscreen` driver it gets an EGL context with no compositor
  * (Mesa's software GL is enough); on `dummy` there is no GL, which is the machine the fallback is for. Run with
  * `sbt sdlNativeTest -Dserenity.sdl3.library.path=<directory holding libSDL3.so.0>`.
  */
@DoNotDiscover
class SdlGlWindowSpec extends AnyFlatSpec with Matchers:

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  private def settings(driver: String) = SdlGlWindow.Settings("gl window spec", 96, 64, Some(driver))

  private def onOffscreen[A](use: SdlGlWindow => IO[A]): A =
    SdlGlWindow
      .open(sdl, settings("offscreen"))
      .use {
        case Right(window) => use(window)
        case Left(error)   => IO.raiseError(new AssertionError(s"no GL window: ${error.describe}"))
      }
      .unsafeRunSync()

  "An SDL GL window" should "open with a current context at the size asked for" taggedAs SdlNativeTest in {
    val (size, renderer) = onOffscreen(window => (window.pixelSize, window.renderer).tupled)
    size shouldBe (96, 64)
    renderer should not be empty
  }

  it should "show the colour it was cleared to" taggedAs SdlNativeTest in {
    val pixel = onOffscreen { window =>
      window.clear(0.0f, 1.0f, 0.0f) *> window.onSdlThread(owner => new GlProbe(owner).pixel(10, 10))
    }
    pixel shouldBe Vector(0, 255, 0, 255)
  }

  it should "swap the cleared frame to the screen" taggedAs SdlNativeTest in {
    onOffscreen(window => window.clearAndSwap(0.2f, 0.4f, 0.6f)) shouldBe Right(())
  }

  it should "run what is posted on the SDL thread, in the order it was posted" taggedAs SdlNativeTest in {
    val (order, threads) = onOffscreen { window =>
      IO {
        val ran     = new java.util.concurrent.ConcurrentLinkedQueue[(Int, String)]()
        val allDone = new java.util.concurrent.CountDownLatch(50)
        (1 to 50).foreach { index =>
          window.post { _ =>
            val _ = ran.add((index, Thread.currentThread().getName))
            allDone.countDown()
          }
        }
        allDone.await(5, java.util.concurrent.TimeUnit.SECONDS) shouldBe true
        val seen = scala.jdk.CollectionConverters.IteratorHasAsScala(ran.iterator()).asScala.toList
        (seen.map(_._1), seen.map(_._2).distinct)
      }
    }
    order shouldBe (1 to 50).toList
    threads shouldBe List("serenity-sdl")
  }

  it should "keep running what is posted after a posted task throws" taggedAs SdlNativeTest in {
    val ran = onOffscreen { window =>
      IO {
        val after = new java.util.concurrent.CountDownLatch(1)
        window.post(_ => throw new IllegalStateException("boom"))
        window.post(_ => after.countDown())
        after.await(5, java.util.concurrent.TimeUnit.SECONDS)
      }
    }
    ran shouldBe true
  }

  it should "complete awaitClose when the window is asked to close" taggedAs SdlNativeTest in {
    onOffscreen { window =>
      window.awaitClose.timeout(50.millis).attempt.map(_.isLeft) <*
        window.onSdlThread(_.pushQuit()) <*
        window.awaitClose.timeout(5.seconds)
    } shouldBe true
  }

  it should "report a resize once after the window is resized" taggedAs SdlNativeTest in {
    val (first, second) = onOffscreen { window =>
      for
        _      <- window.onSdlThread(owner => owner.setWindowSize(window.handle, 120, 80))
        _      <- IO.sleep(200.millis)
        first  <- window.takeResize
        second <- window.takeResize
      yield (first, second)
    }
    first shouldBe Some((120, 80))
    second shouldBe None
  }

  it should "take an event another thread queues while it waits, and wait again" taggedAs SdlNativeTest in {
    val seen = onOffscreen { window =>
      window.events
        .collect { case SdlEvent.Stamped(SdlEvent.Key(_, _, _, code, _), _) => code }
        .take(20)
        .compile
        .toList
        .background
        .use(reading =>
          (1 to 20).toList.traverse_(code => IO.sleep(5.millis) *> IO.blocking(sdl.pushKey(down = true, code, 0))) *>
            reading.flatMap(_.embedNever)
        )
        .timeout(10.seconds)
    }
    seen shouldBe (1 to 20).toList
  }

  it should "queue input from the calling thread while its own is busy, as the OS does" taggedAs SdlNativeTest in {
    val events = onOffscreen { window =>
      val busy = new java.util.concurrent.CountDownLatch(1)
      IO(window.post(_ => busy.await())) *>
        (window.pushText("q") *> window.pushKey(down = true, key = 0x61, modifiers = 0))
          .timeout(5.seconds)
          .guarantee(IO(busy.countDown())) *>
        window.events
          .map(_.event)
          .collect { case text: SdlEvent.TextInput => text; case key: SdlEvent.Key => key }
          .take(2)
          .compile
          .toList
          .timeout(5.seconds)
    }
    events shouldBe List(
      SdlEvent.TextInput("q"),
      SdlEvent.Key(down = true, repeat = false, scancode = 0, key = 0x61, modifiers = 0)
    )
  }

  it should "keep its own wake-ups out of the events" taggedAs SdlNativeTest in {
    val events = onOffscreen { window =>
      (1 to 20).toList.traverse_(_ => window.onSdlThread(_ => ())) *>
        window.onSdlThread(_.pushKey(down = true, 0x61, 0)) *>
        window.events
          .map(_.event)
          .takeThrough { case _: SdlEvent.Key => false; case _ => true }
          .compile
          .toList
          .timeout(5.seconds)
    }
    events.collect { case unknown: SdlEvent.Unknown => unknown } shouldBe empty
  }

  it should "have text input active once it is open" taggedAs SdlNativeTest in {
    onOffscreen(window => window.onSdlThread(_.textInputActive(window.handle))) shouldBe true
  }

  it should "publish a pushed key event with a timestamp no later than SDL's clock" taggedAs SdlNativeTest in {
    val (stamped, clockAfter) = onOffscreen { window =>
      for
        _ <- window.onSdlThread(_.pushKey(down = true, key = 0x61, modifiers = 0))
        stamped <- window.events
          .collectFirst { case key @ SdlEvent.Stamped(_: SdlEvent.Key, _) => key }
          .compile
          .lastOrError
          .timeout(5.seconds)
        clockAfter <- window.onSdlThread(_.ticksNanos)
      yield (stamped, clockAfter)
    }
    stamped.event shouldBe SdlEvent.Key(down = true, repeat = false, scancode = 0, key = 0x61, modifiers = 0)
    stamped.timestampNanos should be > 0L
    stamped.timestampNanos should be <= clockAfter
  }

  it should "publish pushed text as a text event with SDL's timestamp, and keep its characters" taggedAs SdlNativeTest in {
    val stamped = onOffscreen { window =>
      window.onSdlThread(_.pushText("aé中")) *>
        window.events
          .collectFirst { case text @ SdlEvent.Stamped(_: SdlEvent.TextInput, _) => text }
          .compile
          .lastOrError
          .timeout(5.seconds)
    }
    stamped.event shouldBe SdlEvent.TextInput("aé中")
    stamped.timestampNanos should be > 0L
  }

  "An SDL GL window on a Wayland compositor" should "draw and swap on the compositor's surface" taggedAs SdlNativeTest in {
    assume(sys.env.contains("WAYLAND_DISPLAY"), "no Wayland compositor to open a window on")
    val (driver, pixel, swapped) = SdlGlWindow
      .open(sdl, settings("wayland"))
      .use {
        case Right(window) =>
          for
            _       <- window.clear(1.0f, 0.0f, 0.0f)
            pixel   <- window.onSdlThread(owner => new GlProbe(owner).pixel(10, 10))
            swapped <- window.swap
            driver  <- window.onSdlThread(_.currentVideoDriver)
          yield (driver, pixel, swapped)
        case Left(error) => IO.raiseError(new AssertionError(s"no GL window: ${error.describe}"))
      }
      .unsafeRunSync()
    driver shouldBe Some("wayland")
    pixel shouldBe Vector(255, 0, 0, 255)
    swapped shouldBe Right(())
  }

  it should "be known to the compositor as Serenity, so window rules and the desktop's icon can match it" taggedAs SdlNativeTest in {
    assume(onSway, "no sway to ask what it calls the window")
    val windows = SdlGlWindow
      .open(sdl, settings("wayland"))
      .use {
        case Right(window) => window.clearAndSwap(0.0f, 0.0f, 0.0f) *> windowsOfSway.iterateUntil(_.contains("app_id"))
        case Left(error)   => IO.raiseError(new AssertionError(s"no GL window: ${error.describe}"))
      }
      .timeout(10.seconds)
      .unsafeRunSync()
    windows should include("\"app_id\": \"serenity\"")
  }

  // Read apart from `assume`, which would print the whole environment into the log of a run without one.
  private def onSway: Boolean = sys.env.contains("SWAYSOCK")

  private def windowsOfSway: IO[String] =
    IO.blocking(Process(List("swaymsg", "--raw", "--type", "get_tree")).!!) <* IO.sleep(50.millis)

  "Opening a GL window where SDL has no GL" should "refuse with SDL's reason, so the caller falls back" taggedAs SdlNativeTest in {
    val opened = SdlGlWindow.open(sdl, settings("dummy")).use(opened => IO.pure(opened.map(_ => ()))).unsafeRunSync()
    opened match
      case Left(SdlError.Call(_, message)) => message should include("OpenGL")
      case other                           => fail(s"expected a refusal, got $other")
  }

  it should "leave SDL usable for the next window" taggedAs SdlNativeTest in {
    SdlGlWindow.open(sdl, settings("dummy")).use(opened => IO.pure(opened.isLeft)).unsafeRunSync() shouldBe true
    onOffscreen(_.pixelSize) shouldBe (96, 64)
  }
