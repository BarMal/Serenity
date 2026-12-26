package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary}
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory

class EndToEndConfigThemingSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  "End-to-end config-driven theming" should "preserve theme configuration through editor operations" in {
    val themeManager = AppThemeManager.create
    val stateManager = acquire(
      StateManager
        .apply(LoggerFactory[IO].getLogger, dictionaryCache = SharedDictionary.default)(using
          com.serenity.rope.Balance.default,
          LoggerFactory[IO]
        )
    )
      .unsafeRunSync()

    // Set up with light theme
    val theme = themeManager.loadTheme("light").unsafeRunSync()
    stateManager.updateState(state => state.copy(persisted = state.persisted.copy(theme = theme))).unsafeRunSync()

    // Perform typical editor operations
    val bufferId = stateManager.createBuffer("function test() { return 'hello'; }", None).unsafeRunSync()
    val paneId   = stateManager.createPane(Some(bufferId)).unsafeRunSync()

    // Verify theme is preserved
    val finalState = stateManager.getCurrentState.unsafeRunSync()
    finalState.persisted.theme.name shouldBe "light"
    finalState.persisted.buffers should contain key bufferId
    finalState.persisted.layout.editorPanes should contain key paneId
  }

  it should "allow theme reloading without losing application state" in {
    val themeManager = AppThemeManager.create
    val stateManager = acquire(
      StateManager
        .apply(LoggerFactory[IO].getLogger, dictionaryCache = SharedDictionary.default)(using
          com.serenity.rope.Balance.default,
          LoggerFactory[IO]
        )
    )
      .unsafeRunSync()

    // Set up application with content
    val bufferId = stateManager.createBuffer("val x = 42\nval y = \"hello\"", None).unsafeRunSync()
    stateManager.createPane(Some(bufferId)).unsafeRunSync()

    // Switching, unlike loading, makes "dark" the theme the manager reloads
    val (_, applyInitial) = themeManager.switchTheme("dark").unsafeRunSync()
    stateManager.updateState(applyInitial).unsafeRunSync()

    val stateBeforeReload = stateManager.getCurrentState.unsafeRunSync()

    // Reload theme (simulating config file change)
    val (reloaded, themeUpdate) = themeManager.reloadCurrentTheme.unsafeRunSync().getOrElse(fail("no theme to reload"))
    stateManager.updateState(themeUpdate).unsafeRunSync()

    val stateAfterReload = stateManager.getCurrentState.unsafeRunSync()

    // Theme should be reloaded but other state preserved
    reloaded.name shouldBe "dark"
    stateAfterReload.persisted.theme.name shouldBe "dark"
    stateAfterReload.persisted.buffers shouldBe stateBeforeReload.persisted.buffers
    stateAfterReload.persisted.layout shouldBe stateBeforeReload.persisted.layout
  }
