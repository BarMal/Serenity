package com.serenity.app

import java.awt.event.{MouseEvent, MouseWheelEvent}
import java.nio.file.{Files, Path}
import javax.swing.JPanel

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.command.{Command, CommandCategory, CommandIntent, InterfaceChromeIntent, SettingsIntent}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ChromeElement, ConfigManager, SummonConfig}
import com.serenity.input.InputRouter
import com.serenity.keystroke.events.{Event, MouseWheel}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.testkit.SharedDictionary
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.terminal.SwingInputHandler
import com.serenity.{StateManagerTestSupport, TestTemp}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The window and terminal handlers read wheel lines, the summon chord and cursor peek from the router on their own
  * threads, so a config change has to reach the router when it is committed, not when the next input batch runs.
  */
class InputRouterSettingsSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val StreamObservationTimeout = 10.seconds

  private def configFile: Path = TestTemp.directory("input-router-settings").resolve("config.conf")

  private def editorOn(configPath: Path): StateManager =
    acquire(
      StateManager(
        testLogger("InputRouterSettingsSpec"),
        sessionRootOverride = Some(TestTemp.directory("input-router-settings-session")),
        initialConfig = AppConfig.default,
        configPersistencePath = Some(configPath),
        dictionaryCache = SharedDictionary.cacheFor(AppConfig.default)
      )
    ).unsafeRunSync()

  private def followedBy(stateManager: StateManager): InputRouter[IO, Event] =
    val router = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    stateManager.runtimeLifecycle.observeCommits(InputRouterSettings.follow(router)).unsafeRunSync()
    router

  private def reloadFromWatcher(stateManager: StateManager): Unit =
    (stateManager.fileService.configWatch.traverse_(_.reload) >> stateManager.runtimeLifecycle.awaitEffects)
      .unsafeRunSync()

  private def oneNotchDown(router: InputRouter[IO, Event]): Option[List[Event]] =
    val component = new JPanel()
    val metrics   = () => CellMetrics(8, 16, 13)
    val handler   = new SwingInputHandler[IO, Event](component, router, metrics, metrics, () => router.wheelScrollLines)
    component.getMouseWheelListeners.head.mouseWheelMoved(
      new MouseWheelEvent(
        component,
        MouseEvent.MOUSE_WHEEL,
        1L,
        0,
        0,
        0,
        0,
        0,
        0,
        false,
        MouseWheelEvent.WHEEL_UNIT_SCROLL,
        1,
        1,
        1.0
      )
    )
    handler.eventStream.take(1).compile.toList.unsafeRunTimed(StreamObservationTimeout)

  "A config file edited outside the editor" should "scroll the very next wheel notch by its new wheel lines" in {
    val path         = configFile
    val stateManager = editorOn(path)
    val router       = followedBy(stateManager)

    Files.writeString(path, ConfigManager.configToString(AppConfig.default.withWheelScrollLines(7)))
    reloadFromWatcher(stateManager)

    oneNotchDown(router) shouldBe Some(List(MouseWheel(0, 0, 7, Some(0), Some(0))))
  }

  it should "hand the router its summon chord and cursor peek setting as well" in {
    val path         = configFile
    val stateManager = editorOn(path)
    val router       = followedBy(stateManager)
    val summon       = SummonConfig().withLetter(ChromeElement.Scrollbar, Some('x'))
    val edited       = AppConfig.default.withSummon(summon).withCommandRunnerCursorPeekEnabled(true)

    Files.writeString(path, ConfigManager.configToString(edited))
    reloadFromWatcher(stateManager)

    (router.summonConfig, router.cursorPeekEnabled) shouldBe (summon, true)
  }

  "A wheel lines edit made in Settings" should "reach the router before any further input" in {
    val stateManager = editorOn(configFile)
    val router       = followedBy(stateManager)

    stateManager
      .executeCommand(
        Command.typed(
          "set-wheel-scroll-lines",
          "Set wheel scroll lines",
          CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetWheelScrollLines(9))),
          CommandCategory.View
        )
      )
      .unsafeRunSync()

    router.wheelScrollLines shouldBe 9
  }
