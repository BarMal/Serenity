package com.serenity

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import com.serenity.app.{AppRuntime, AppRuntimeBetweenFrames}
import com.serenity.config.AppConfig
import com.serenity.frontend.FrontendRuntime
import com.serenity.input.InputHandler
import com.serenity.keystroke.KeyStrokeInfo
import com.serenity.keystroke.events.{Event, InsertChar}
import com.serenity.rope.Balance
import com.serenity.state.manager.{RenderCaches, ScrollCounting, StateManager}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.ViewportSize
import fs2.Stream
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}
import org.typelevel.log4cats.{Logger, LoggerFactory}

/** Once the first frame is shown and no input has come in for a moment, the runtime hands the window's surfaces the
  * work its next frame would otherwise do, without making the first frame or anything after it wait for that work. A
  * keystroke that comes first is drawn as it always was: its frame does that work itself.
  */
class AppRuntimeBetweenFramesSpec extends AnyFlatSpec with Matchers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]
  given Logger[IO]        = NoOpLogger[IO]

  private object SilentInput extends InputHandler[IO]:
    override def keyStrokeInfoStream: Stream[IO, KeyStrokeInfo] = Stream.never
    override def eventStream: Stream[IO, Event]                 = Stream.never
    override def shutdown: IO[Unit]                             = IO.unit

  /** Someone typing straight away, before the first frame has been up for a moment. */
  private object EagerTypist extends InputHandler[IO]:
    override def keyStrokeInfoStream: Stream[IO, KeyStrokeInfo] = Stream.never
    override def eventStream: Stream[IO, Event]                 = Stream.emit(InsertChar('x')) ++ Stream.never
    override def shutdown: IO[Unit]                             = IO.unit

  /** What the launch did, in order, until `done` says it has seen enough. */
  private def launch(
    betweenFrames: Ref[IO, Vector[String]] => RenderCaches => IO[Unit],
    onFrame: RenderCaches => IO[Unit] = _ => IO.unit,
    input: InputHandler[IO] = SilentInput,
    linger: FiniteDuration = Duration.Zero
  )(done: Vector[String] => Boolean): Vector[String] =
    val program = Ref.of[IO, Vector[String]](Vector.empty).flatMap { log =>
      val frame = (_: AppState, _: Boolean, _: Option[RenderColor], _: Damage, caches: RenderCaches) =>
        onFrame(caches) >> log.update(_ :+ "frame")
      val manager = (logger: Logger[IO], _: ScrollCounting) =>
        IO.blocking(TestTemp.directory("between-frames")).flatMap { root =>
          StateManager(logger, sessionRootOverride = Some(root), layoutMeasurerFor = TestMeasure.layoutMeasurerFor)
        }
      AppRuntime.run(
        initialViewportSize = ViewportSize(100, 30),
        checkResize = IO.pure(None),
        runtime = FrontendRuntime(
          inputHandler = _ => IO.pure(input),
          renderFull = frame,
          renderCursorOnly = frame,
          betweenFrames = betweenFrames(log)
        ),
        appConfig = AppConfig.default.withStartupWarmUp(false),
        makeStateManager = Some(manager),
        onFirstFrame = log.update(_ :+ "first frame shown"),
        awaitExternalQuit = (IO.sleep(20.millis) >> log.get).iterateUntil(done) >> IO.sleep(linger)
      ) >> log.get
    }
    program.unsafeRunTimed(20.seconds).getOrElse(fail("the launch did not finish within 20 seconds"))

  "The work between frames" should "run once, after the first frame is shown and no input came in for a moment" in {
    val log = launch(log => _ => log.update(_ :+ "between frames"))(_.contains("between frames"))
    log.filter(_ != "frame").take(2) shouldBe Vector("first frame shown", "between frames")
    log.count(_ == "between frames") shouldBe 1
    log.indexOf("frame") should be < log.indexOf("first frame shown")
  }

  it should "be given the caches the frames are drawn with" in {
    val drawnWith = Ref.unsafe[IO, Option[RenderCaches]](None)
    val givenTo   = Ref.unsafe[IO, Option[RenderCaches]](None)
    launch(
      log => caches => givenTo.set(Some(caches)) >> log.update(_ :+ "between frames"),
      caches => drawnWith.update(_.orElse(Some(caches)))
    )(_.contains("between frames"))
    val (drawn, handed) = (drawnWith.get, givenTo.get).tupled.unsafeRunSync()
    (drawn.isDefined, drawn.zip(handed).exists(_ eq _)) shouldBe ((true, true))
  }

  it should "hold nothing up, even when it never finishes" in {
    val log = launch(_ => _ => IO.never)(_.contains("first frame shown"))
    log should contain("first frame shown")
  }

  it should "be left to the frames when the user's input comes in first" in {
    val log = launch(
      log => _ => log.update(_ :+ "between frames"),
      input = EagerTypist,
      linger = AppRuntimeBetweenFrames.QuietBeforeBetweenFrames * 3
    )(_.contains("first frame shown"))
    log should not contain "between frames"
  }
