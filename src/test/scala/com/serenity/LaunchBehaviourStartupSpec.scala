package com.serenity

import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.app.AppStartup
import com.serenity.config.{AppConfig, LaunchBehaviour}
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.manager.{SessionStartupInfo, StateManager}
import com.serenity.state.models.*
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Launching without a file opens the start page, or, when the setting says so, the last session (#2422). The last
  * session falls back to the start page, saying why, when there is none to open or it cannot be read: a launch never
  * leaves an empty window.
  */
class LaunchBehaviourStartupSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val viewport = ViewportSize(80, 24)

  private def config(behaviour: LaunchBehaviour): AppConfig =
    AppConfig.conventional.withLaunchBehaviour(behaviour)

  /** A state manager over its own session directory, holding a saved session with `document` open. */
  private def withSavedSession(document: Path): StateManager =
    val root  = TestTemp.directory("launch-session")
    val first = stateManagerOver(root)
    first.fileOpener.openFile(document).unsafeRunSync()
    awaitOpened(first, document).unsafeRunSync()
    first.saveSession.unsafeRunSync()
    stateManagerOver(root)

  private def stateManagerOver(root: Path): StateManager =
    acquire(
      StateManager
        .apply(
          testLogger("LaunchBehaviourStartupSpec"),
          sessionRootOverride = Some(root),
          dictionaryCache = testkit.SharedDictionary.default,
          layoutMeasurerFor = testkit.TestMeasure.layoutMeasurerFor
        )
    )
      .unsafeRunSync()

  private def launched(
    stateManager: StateManager,
    behaviour: LaunchBehaviour,
    startupInfo: StateManager => SessionStartupInfo = _.sessionStartupInfo
  ): AppState =
    AppStartup
      .initializeState(stateManager, startupInfo(stateManager), Theme.default, viewport, config(behaviour))
      .unsafeRunSync()

  private def document: Path =
    val path = TestTemp.file("launch-document", ".txt")
    Files.writeString(path, "left open last time")
    path

  private def startPage(state: AppState): StartupPage =
    state.startPageSurface
      .map(_.content)
      .collect { case SurfaceContent.StartPage(page) => page }
      .getOrElse(fail("expected the start page"))

  "Launching with the start page setting" should "show the start page even when a session was saved" in {
    val stateManager = withSavedSession(document)

    val state = launched(stateManager, LaunchBehaviour.StartPage)

    startPage(state).resume shouldBe defined
    state.persisted.buffers shouldBe empty
  }

  "Launching with the last session setting" should "open the last session directly" in {
    val path         = document
    val stateManager = withSavedSession(path)

    val state = launched(stateManager, LaunchBehaviour.LastSession)

    state.startPageSurface shouldBe None
    state.persisted.buffers.values.flatMap(_.document.filePath) should contain(path)
    state.focusedBufferId shouldBe defined
  }

  it should "show the start page, saying so, when there is no previous session" in {
    val stateManager = stateManagerOver(TestTemp.directory("launch-no-session"))

    val state = launched(stateManager, LaunchBehaviour.LastSession)

    startPage(state).statusMessage shouldBe Some("No previous session found")
    state.persisted.buffers shouldBe empty
  }

  it should "show the start page, saying why, when the last session cannot be loaded" in {
    val stateManager = stateManagerOver(TestTemp.directory("launch-failing-session"))
    val failing = (manager: StateManager) =>
      manager.sessionStartupInfo.copy(
        sessionExists = IO.pure(true),
        lastSession = IO.raiseError(new java.io.IOException("disk unreadable"))
      )

    val state = launched(stateManager, LaunchBehaviour.LastSession, failing)

    startPage(state).statusMessage shouldBe Some("Couldn't open the last session: disk unreadable")
    state.persisted.buffers shouldBe empty
  }

  it should "show the start page, saying so, when the last session had no documents open" in {
    val stateManager = stateManagerOver(TestTemp.directory("launch-empty-session"))
    val noDocuments =
      AppState.initial.copy(persisted = AppState.initial.persisted.copy(buffers = Map.empty, bufferOrder = Nil))
    val nothingOpen = (manager: StateManager) =>
      manager.sessionStartupInfo.copy(sessionExists = IO.pure(true), lastSession = IO.pure(Some(noDocuments)))

    val state = launched(stateManager, LaunchBehaviour.LastSession, nothingOpen)

    startPage(state).statusMessage shouldBe Some("The last session had no open documents.")
    state.persisted.buffers shouldBe empty
  }
