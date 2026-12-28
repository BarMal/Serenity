package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO}
import com.serenity.TestTemp
import com.serenity.app.AppRuntime
import com.serenity.config.AppConfig
import com.serenity.frontend.FrontendRuntime
import com.serenity.input.{InputHandler, SystemClipboard}
import com.serenity.keystroke.KeyStrokeInfo
import com.serenity.keystroke.events.Event
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{SharedDictionary, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.ViewportSize
import fs2.Stream
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{Logger, LoggerFactory, LoggerName}

/** A runtime that ends without quitting -- cancelled from outside, or failed at startup -- still owns its state
  * manager's effect lanes, so it must release them on the way out (#3133).
  */
class AppRuntimeCancelReleaseSpec extends AnyFlatSpec with Matchers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]
  given Logger[IO]        = LoggerFactory[IO].getLogger(using LoggerName("AppRuntimeCancelReleaseSpec"))

  private object SilentInputHandler extends InputHandler[IO]:
    override def keyStrokeInfoStream: Stream[IO, KeyStrokeInfo] = Stream.never
    override def eventStream: Stream[IO, Event]                 = Stream.never
    override def shutdown: IO[Unit]                             = IO.unit

  private val drawNothing =
    (_: AppState, _: Boolean, _: Option[RenderColor], _: Damage, _: RenderCaches) => IO.unit

  "a runtime cancelled before it quits" should "shut its state manager's effects down" in {
    val program = for
      manager    <- Deferred[IO, StateManager]
      firstFrame <- Deferred[IO, Unit]
      runtime <- AppRuntime
        .run(
          systemClipboard = SystemClipboard.infallible[IO](read = IO.none, write = _ => IO.unit),
          initialViewportSize = ViewportSize(120, 40),
          checkResize = IO.pure(None),
          runtime = FrontendRuntime(_ => IO.pure(SilentInputHandler), drawNothing, drawNothing),
          appConfig = AppConfig.default,
          makeStateManager = Some((logger, _) =>
            StateManager
              .apply(
                logger,
                sessionRootOverride = Some(TestTemp.directory("app-runtime-cancel-release")),
                dictionaryCache = SharedDictionary.default,
                layoutMeasurerFor = TestMeasure.layoutMeasurerFor
              )
              .evalTap(manager.complete)
          ),
          onFirstFrame = firstFrame.complete(()).void,
          awaitExternalQuit = IO.never,
          registerResizeCallback = _ => ()
        )
        .start
      _        <- firstFrame.get.timeout(60.seconds)
      _        <- runtime.cancel
      started  <- manager.get
      shutDown <- started.operations.awaitEffectsShutDown.timeout(30.seconds).attempt
    yield shutDown.isRight
    program.unsafeRunSync() shouldBe true
  }
