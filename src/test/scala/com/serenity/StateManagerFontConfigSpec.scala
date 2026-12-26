package com.serenity

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.command.{Command, CommandCategory, CommandIntent, FontIntent, SessionIntent, SettingsIntent}
import com.serenity.config.ConfigManagerTestSupport
import com.serenity.keystroke.events.*
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.testkit.SharedDictionary
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.{FontConfig, TextScaleMode}
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StateManagerFontConfigSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val CodeFontSettingsGroupId = "settings-code-font"
  private val UiFontSettingsGroupId   = "settings-ui-font"

  private def openRunner(stateManager: StateManager): Unit =
    stateManager.applyEvent(ToggleCommandRunner).unsafeRunSync()

  private def openSettingsSubmenu(stateManager: StateManager, groupId: String): Unit =
    openRunner(stateManager)
    settingsGroupSearchTerm(groupId).foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()

  private def settingsGroupSearchTerm(groupId: String): String =
    groupId match
      case CodeFontSettingsGroupId => "code font"
      case UiFontSettingsGroupId   => "ui font"
      case other                   => other.stripPrefix("settings-").replace("-", " ")

  "StateManager" should "invoke the runtime font callback when changing code font size from font settings" in {
    val observed = AtomicReference[List[FontConfig]](Nil)
    val stateManager =
      createStateManager("StateManagerFontConfigSpec", config => IO(observed.updateAndGet(_ :+ config)))

    openSettingsSubmenu(stateManager, CodeFontSettingsGroupId)
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    List('1', '3').foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()

    observed.get() should not be empty
    observed.get().last.codeFontSize shouldBe 13.0f
  }

  it should "invoke the runtime font callback when changing UI font size from UI font settings" in {
    val observed = AtomicReference[List[FontConfig]](Nil)
    val stateManager =
      createStateManager("StateManagerFontConfigSpec", config => IO(observed.updateAndGet(_ :+ config)))

    openSettingsSubmenu(stateManager, UiFontSettingsGroupId)
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    List('1', '5').foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()

    observed.get() should not be empty
    observed.get().last.uiFontSize shouldBe 15.0f
  }

  it should "invoke the runtime font callback when changing code ligature shaping from font settings" in {
    val observed = AtomicReference[List[FontConfig]](Nil)
    val stateManager =
      createStateManager("StateManagerFontConfigSpec", config => IO(observed.updateAndGet(_ :+ config)))

    openSettingsSubmenu(stateManager, CodeFontSettingsGroupId)
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    stateManager.applyEvent(MoveRight).unsafeRunSync()

    observed.get() should not be empty
    observed.get().last.codeLigatures shouldBe false
  }

  it should "invoke the runtime font callback when changing UI font family from UI font settings" in {
    val observed = AtomicReference[List[FontConfig]](Nil)
    val stateManager =
      createStateManager("StateManagerFontConfigSpec", config => IO(observed.updateAndGet(_ :+ config)))

    openSettingsSubmenu(stateManager, UiFontSettingsGroupId)
    stateManager.applyEvent(Enter).unsafeRunSync()
    stateManager.applyEvent(Enter).unsafeRunSync()

    observed.get() should not be empty
    observed.get().last.uiFontFamily shouldBe FontLoader.FontFamilyCatalog.system.ui.head
  }

  it should "leave text unscaled when switching to auto text scale at runtime" in {
    val observed = AtomicReference[List[FontConfig]](Nil)
    val initialConfig = com.serenity.config.AppConfig.default.withFontConfig(
      FontConfig(textScaleMode = TextScaleMode.Manual, textScaleMultiplier = 1.5)
    )
    val stateManager =
      createStateManager(
        "StateManagerFontConfigSpec",
        config => IO(observed.updateAndGet(_ :+ config)),
        initialConfig = initialConfig
      )

    stateManager
      .executeCommand(
        Command.typed(
          "text-scale-auto",
          "Set text scale to auto",
          CommandIntent.Settings(SettingsIntent.Font(FontIntent.SetTextScaleMode(TextScaleMode.Auto))),
          CommandCategory.View
        )
      )
      .unsafeRunSync()

    val fontConfig = stateManager.getCurrentState.unsafeRunSync().persisted.config.editorConfig.fontConfig
    fontConfig.textScaleMode shouldBe TextScaleMode.Auto
    fontConfig.textScaleMultiplier shouldBe 1.0
    observed.get() should not be empty
    observed.get().last.textScaleMultiplier shouldBe 1.0
  }

  // A resize is how a window reaches a display of another scale; the renderer takes that scale, the fonts must not
  // (#2389).
  it should "leave auto text scale and the fonts untouched when the viewport is resized" in {
    val observed = AtomicReference[List[FontConfig]](Nil)
    val stateManager =
      createStateManager(
        "StateManagerFontConfigSpec",
        config => IO(observed.updateAndGet(_ :+ config)),
        initialConfig =
          com.serenity.config.AppConfig.default.withFontConfig(FontConfig(textScaleMode = TextScaleMode.Auto))
      )
    val before = stateManager.getCurrentState.unsafeRunSync().persisted.config.editorConfig.fontConfig

    List(ViewportSize(120, 40), ViewportSize(240, 80), ViewportSize(120, 40)).foreach { size =>
      stateManager.handleViewportResize(size).unsafeRunSync()
    }

    stateManager.getCurrentState.unsafeRunSync().persisted.config.editorConfig.fontConfig shouldBe before
    before.textScaleMultiplier shouldBe 1.0
    observed.get() shouldBe empty
  }

  it should "persist font family changes made through UI font settings, and keep them after a restart and resume" in {
    val sessionRoot = TestTemp.directory("font-config-persistence")
    val configFile  = sessionRoot.resolve("config.conf")
    val expectedFont =
      FontLoader.FontFamilyCatalog.system.ui.lift(1).getOrElse(FontLoader.FontFamilyCatalog.system.ui.head)
    val stateManager =
      acquire(
        StateManager
          .apply(
            testLogger("StateManagerFontConfigSpec"),
            sessionRootOverride = Some(sessionRoot),
            configPersistencePath = Some(configFile),
            dictionaryCache = SharedDictionary.default
          )
      )
        .unsafeRunSync()

    openSettingsSubmenu(stateManager, UiFontSettingsGroupId)
    stateManager.applyEvent(Enter).unsafeRunSync()
    if FontLoader.FontFamilyCatalog.system.ui.size > 1 then stateManager.applyEvent(MoveDown).unsafeRunSync()
    stateManager.applyEvent(Enter).unsafeRunSync()
    stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()
    stateManager.saveSession.unsafeRunSync()

    // A restart loads config.conf at startup, then resumes the session saved by the earlier run.
    val saved = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))
    saved.editorConfig.fontConfig.uiFontFamily shouldBe expectedFont
    val restarted =
      acquire(
        StateManager
          .apply(
            testLogger("StateManagerFontConfigSpec"),
            sessionRootOverride = Some(sessionRoot),
            initialConfig = saved,
            dictionaryCache = SharedDictionary.cacheFor(saved)
          )
      )
        .unsafeRunSync()
    restarted
      .executeCommand(
        Command.typed(
          "restore-session",
          "Restore session",
          CommandIntent.Session(SessionIntent.StartupRestoreSession),
          CommandCategory.View
        )
      )
      .unsafeRunSync()

    restarted.getCurrentState.unsafeRunSync().persisted.config.editorConfig.fontConfig.uiFontFamily shouldBe
      expectedFont
  }

  it should "persist font size changes made through code font settings to the config file" in {
    val configFile = TestTemp.directory("font-config-file").resolve("config.conf")
    val stateManager =
      acquire(
        StateManager
          .apply(
            testLogger("StateManagerFontConfigSpec"),
            configPersistencePath = Some(configFile),
            dictionaryCache = SharedDictionary.default
          )
      )
        .unsafeRunSync()

    openSettingsSubmenu(stateManager, CodeFontSettingsGroupId)
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    stateManager.applyEvent(MoveDown).unsafeRunSync()
    List('1', '6').foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())
    stateManager.applyEvent(Enter).unsafeRunSync()

    // The config file is written on the Config lane after the dispatch returns (#1697).
    stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()
    val saved = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))
    saved.editorConfig.fontConfig.codeFontSize shouldBe 16.0f
  }

  it should "persist font family changes made through UI font settings to the config file" in {
    val configFile = TestTemp.directory("font-family-config-file").resolve("config.conf")
    val expectedFont =
      FontLoader.FontFamilyCatalog.system.ui.lift(1).getOrElse(FontLoader.FontFamilyCatalog.system.ui.head)
    val stateManager =
      acquire(
        StateManager
          .apply(
            testLogger("StateManagerFontConfigSpec"),
            configPersistencePath = Some(configFile),
            dictionaryCache = SharedDictionary.default
          )
      )
        .unsafeRunSync()

    openSettingsSubmenu(stateManager, UiFontSettingsGroupId)
    stateManager.applyEvent(Enter).unsafeRunSync()
    if FontLoader.FontFamilyCatalog.system.ui.size > 1 then stateManager.applyEvent(MoveDown).unsafeRunSync()
    stateManager.applyEvent(Enter).unsafeRunSync()

    // The config file is written on the Config lane after the dispatch returns (#1697).
    stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()
    val saved = ConfigManagerTestSupport.loadConfig(Some(configFile.toString))
    saved.editorConfig.fontConfig.uiFontFamily shouldBe expectedFont
  }
