package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.config.{AppConfig, ThemeFollowConfig}
import com.serenity.keystroke.events.Escape
import com.serenity.rope.Balance
import com.serenity.state.effects.{EffectLanes, Lane, LaneKey, LanePolicy}
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.BufferId
import com.serenity.testkit.AwaitCondition.awaitValue
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import com.serenity.ui.theme.appearance.{OsAppearance, OsAppearanceDetector}
import com.serenity.{ClosePromptFixtures, TestTemp}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger
import org.typelevel.log4cats.slf4j.Slf4jFactory

/** A write made off the dispatcher replaces the app state with one read before it, so an update the dispatcher ran
  * meanwhile, such as a notice, is lost (#3240). Each entry point below is reached from outside the dispatcher in a
  * running app; every commit it makes must still land on it.
  */
class CommitsOnDispatcherSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance                                  = Balance.default
  given org.typelevel.log4cats.LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val dispatcher = StateManagerDispatcher.create(NoOpLogger.impl[IO]).unsafeRunSync()

  "The dispatcher" should "say a request it runs is on the dispatcher" in {
    dispatcher.submit(dispatcher.onDispatcher).unsafeRunSync() shouldBe true
  }

  it should "say so for a posted update too" in {
    (for
      seen <- IO.deferred[Boolean]
      _    <- dispatcher.post(dispatcher.onDispatcher.flatMap(seen.complete).void)
      on   <- seen.get
    yield on).unsafeRunSync() shouldBe true
  }

  it should "say code that only waits on it is not on it" in {
    dispatcher.onDispatcher.unsafeRunSync() shouldBe false
    (dispatcher.submit(IO.unit) >> dispatcher.onDispatcher).unsafeRunSync() shouldBe false
  }

  it should "run a request in place when the caller is already on it, where submitting would deadlock" in {
    dispatcher.submit(dispatcher.ensureOn(dispatcher.onDispatcher)).timeout(5.seconds).unsafeRunSync() shouldBe true
    dispatcher.ensureOn(dispatcher.onDispatcher).unsafeRunSync() shouldBe true
  }

  "A lane job submitted from the dispatcher" should "not count as on the dispatcher" in {
    EffectLanes
      .resource((_, _) => IO.unit, dispatcher.leave)
      .use { lanes =>
        for
          seen <- IO.deferred[Boolean]
          _ <- dispatcher.submit(
            lanes.submit(
              Lane.Keyed(LaneKey.Search, LanePolicy.Sequential),
              dispatcher.onDispatcher.flatMap(seen.complete).void
            )
          )
          on <- seen.get
        yield on
      }
      .unsafeRunSync() shouldBe false
  }

  private def managerWith(followSystem: Boolean, detector: OsAppearanceDetector): IO[StateManager] =
    IO.blocking(TestTemp.directory("commits-on-dispatcher")).flatMap { root =>
      acquire(
        StateManager(
          NoOpLogger.impl[IO],
          sessionRootOverride = Some(root),
          initialConfig = AppConfig.default.withThemeFollowConfig(
            ThemeFollowConfig(followSystem = followSystem, lightTheme = "default-light", darkTheme = "default-dark")
          ),
          appearanceDetector = detector,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
    }

  /** Whether each commit made from now on ran on the dispatcher, in order. */
  private def commitsOnDispatcher(manager: StateManager): IO[IO[List[Boolean]]] =
    Ref.of[IO, List[Boolean]](Nil).flatMap { seen =>
      val operations = manager.operations
      operations
        .observeCommits((_, _) => operations.dispatcher.onDispatcher.flatMap(on => seen.update(_ :+ on)))
        .as(seen.get)
    }

  private def themeName(manager: StateManager): IO[String] = manager.getCurrentState.map(_.persisted.theme.name)

  "Following the system appearance on a focus regain" should "commit its theme switch on the dispatcher" in {
    val program =
      for
        os <- Ref.of[IO, OsAppearance](OsAppearance.Dark)
        manager <- managerWith(
          followSystem = true,
          new OsAppearanceDetector:
            def detect = os.get
        )
        _       <- manager.followSystemAppearance >> awaitValue(themeName(manager))(_ == "default-dark")
        seen    <- commitsOnDispatcher(manager)
        _       <- os.set(OsAppearance.Light) >> manager.followSystemAppearance
        _       <- awaitValue(themeName(manager))(_ == "default-light")
        commits <- seen
      yield commits

    val commits = program.unsafeRunSync()
    commits should not be empty
    all(commits) shouldBe true
  }

  "Following the system appearance before the first frame" should "commit its theme switch on the dispatcher" in {
    val program =
      for
        manager <- managerWith(followSystem = true, OsAppearanceDetector.fixed(OsAppearance.Light))
        seen    <- commitsOnDispatcher(manager)
        _       <- manager.followSystemAppearanceWithin(1.second)
        commits <- seen
      yield commits

    val commits = program.unsafeRunSync()
    commits should not be empty
    all(commits) shouldBe true
  }

  "Opening the last session at startup" should "commit the restored session on the dispatcher" in {
    val program =
      for
        manager <- managerWith(followSystem = false, OsAppearanceDetector.fixed(OsAppearance.Light))
        seen    <- commitsOnDispatcher(manager)
        _       <- manager.sessionStartupInfo.openLastSession
        commits <- seen
      yield commits

    val commits = program.unsafeRunSync()
    commits should not be empty
    all(commits) shouldBe true
  }

  "A quit requested from outside the editor" should "commit its unsaved-changes prompt on the dispatcher" in {
    val program =
      for
        manager <- managerWith(followSystem = false, OsAppearanceDetector.fixed(OsAppearance.Light))
        _ <- manager.updateState { state =>
          val buffer   = state.persisted.buffers(BufferId(0))
          val modified = buffer.copy(document = buffer.document.copy(isDirty = true))
          state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers + (BufferId(0) -> modified)))
        }
        seen  <- commitsOnDispatcher(manager)
        quit  <- manager.runtimeLifecycle.requestQuit.start
        _     <- awaitValue(manager.getCurrentState)(ClosePromptFixtures.closePromptShown(_).isDefined)
        shown <- seen
        _     <- manager.applyEvent(Escape) >> quit.joinWithNever.timeout(10.seconds)
      yield shown

    val commits = program.unsafeRunSync()
    commits should not be empty
    all(commits) shouldBe true
  }
