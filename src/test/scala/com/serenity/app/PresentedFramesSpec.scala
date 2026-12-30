package com.serenity.app

import cats.effect.std.Dispatcher
import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.TestTemp
import com.serenity.frontend.{FramePresenting, FrontendRuntime}
import com.serenity.rope.Balance
import com.serenity.state.manager.{Model, StateManager}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** What the state manager is told is on screen as frames are drawn and presented (#3225, #3297). */
class PresentedFramesSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]

  final private class Window:
    private val presentation = new java.util.concurrent.atomic.AtomicReference[Int => Unit](_ => ())
    private val frames       = new java.util.concurrent.atomic.AtomicInteger(0)

    def publish(): Unit =
      val _ = frames.incrementAndGet()
    def present(): Unit = presentation.get()(frames.get)

    val presenting: FramePresenting = new FramePresenting:
      def published: Int                        = frames.get
      def onPresented(shown: Int => Unit): Unit = presentation.set(shown)

  /** `draw` gives the frame to render and `onScreen` answers what the state manager would read, with `latest` the model
    * the app has moved on to.
    */
  private def rendering(presenting: Option[FramePresenting], onRender: IO[Unit])(
    test: (AppState => IO[Unit], Ref[IO, Model], IO[Option[AppState]]) => IO[Unit]
  ): Unit =
    Dispatcher
      .parallel[IO]
      .use { dispatcher =>
        for
          manager <- acquire(
            StateManager(
              NoOpLogger[IO],
              sessionRootOverride = Some(TestTemp.directory("presented-frames")),
              dictionaryCache = SharedDictionary.default,
              layoutMeasurerFor = TestMeasure.layoutMeasurerFor
            )
          )
          latest <- manager.getModel.flatMap(Ref.of[IO, Model])
          screen <- Ref.of[IO, IO[Option[AppState]]](IO.none)
          runtime = FrontendRuntime(
            inputHandler = _ => IO.raiseError(new IllegalStateException("no input here")),
            renderFull = (_, _, _, _, _) => onRender,
            renderCursorOnly = (_, _, _, _, _) => IO.unit,
            framePresenting = presenting
          )
          render <- PresentedFrames.reportingRender(
            runtime,
            manager.runtimeLifecycle.copy(followScreen = screen.set),
            latest.get,
            dispatcher
          )
          _ <- test(
            state => render(state, true, None, Damage.Everything, manager.renderCaches),
            latest,
            screen.get.flatten
          )
        yield ()
      }
      .unsafeRunSync()

  private def another(state: AppState): AppState = state.copy(runtime = state.runtime.copy())

  "A frame of a frontend that paints straight to the screen" should "be on screen once painted, though the model has moved on" in
    rendering(None, IO.unit) { (render, latest, onScreen) =>
      for
        drawn  <- latest.get.map(_.app)
        before <- onScreen
        _      <- latest.update(model => model.copy(app = another(drawn), commits = model.commits + 1))
        _      <- render(drawn)
        after  <- onScreen
      yield
        before shouldBe None
        after.exists(_ eq drawn) shouldBe true
    }

  "A frame a window presents later" should "be on screen only from then, though the model has moved on" in {
    val window = Window()
    rendering(Some(window.presenting), IO(window.publish())) { (render, latest, onScreen) =>
      for
        first <- latest.get.map(_.app)
        second = another(first)
        _         <- render(first)
        unshown   <- onScreen
        _         <- IO(window.present())
        shown     <- onScreen
        _         <- render(second)
        waiting   <- onScreen
        _         <- IO(window.present())
        presented <- onScreen
      yield
        unshown shouldBe None
        shown.exists(_ eq first) shouldBe true
        waiting.exists(_ eq first) shouldBe true
        presented.exists(_ eq second) shouldBe true
    }
  }
