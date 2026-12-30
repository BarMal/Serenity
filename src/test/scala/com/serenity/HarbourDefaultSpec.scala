package com.serenity

import java.nio.file.{Files, Path}

import _root_.io.circe.Json
import _root_.io.circe.parser.parse
import _root_.io.circe.syntax.*
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.app.AppStartup
import com.serenity.config.{AppConfig, ConfigManagerTestSupport, ConfigVersion, ThemeFollowConfig}
import com.serenity.io.SettledClock
import com.serenity.session.SessionManager
import com.serenity.state.models.AppState
import com.serenity.testkit.{SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.theme.Theme
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Harbour is the theme where none was chosen. Every session names its theme, chosen or not, so one saved while Dark
  * was the default opens in Harbour once, and says so; any other theme, and Dark picked since, stays.
  */
class HarbourDefaultSpec extends AnyFlatSpec with Matchers with OptionValues with StateManagerTestSupport:

  private val beforeHarbour = 8
  private val sinceHarbour  = 9

  private def sessionManagerAt(root: Path): SessionManager =
    SessionManager(
      root,
      AppThemeManager.create,
      testLogger("HarbourDefaultSpec"),
      SessionManager.SessionPolicy.interactive,
      clock = SettledClock.aMinuteAhead
    )

  /** A session saved in `theme` by a build that wrote `schemaVersion`. */
  private def savedIn(theme: Theme, schemaVersion: Int): Path =
    val root    = TestTemp.directory("harbour-default")
    val initial = AppState.initial(AppConfig.conventional)
    val state   = initial.copy(persisted = initial.persisted.copy(theme = theme))
    sessionManagerAt(root).saveSession(state).unsafeRunSync()
    val file = root.resolve("sessions").resolve("session.json")
    val json = parse(Files.readString(file)).toOption.value
    Files.writeString(file, json.deepMerge(Json.obj("schemaVersion" -> schemaVersion.asJson)).noSpaces)
    root

  private def themesOf(root: Path): (Option[String], Option[String]) =
    val manager = sessionManagerAt(root)
    (manager.currentSessionThemeName, manager.loadSession()).tupled
      .map((named, restored) => (named, restored.map(_.persisted.theme.name)))
      .unsafeRunSync()

  private def startPageStatus(root: Path, config: AppConfig = AppConfig.default): String =
    (for
      manager <- acquire(
        com.serenity.state.manager.StateManager(
          testLogger("HarbourDefaultSpec"),
          sessionRootOverride = Some(root),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      theme <- AppStartup.startupTheme(manager.sessionStartupInfo, AppThemeManager.create)
      state <- AppStartup
        .initializeState(manager, manager.sessionStartupInfo, theme, ViewportSize(80, 24), appConfig = config)
    yield state.startPageSurface.map(_.content.toString).getOrElse("")).unsafeRunSync()

  "A first launch" should "open in Harbour" in {
    AppThemeManager.create.initializeWithTheme().unsafeRunSync().name shouldBe "harbour-dark"
    Theme.default.name shouldBe "harbour-dark"
    AppConfig.default.themeFollowConfig.darkTheme shouldBe "harbour-dark"
  }

  "A session saved while Dark was the default" should "open in Harbour, and say so on the start page" in {
    val root = savedIn(Theme.dark, beforeHarbour)

    themesOf(root) shouldBe (Some("harbour-dark"), Some("harbour-dark"))
    startPageStatus(root) should include("The default theme is now Harbour")
  }

  it should "say nothing when the theme follows the operating system" in {
    val following = AppConfig.default.withThemeFollowConfig(ThemeFollowConfig(followSystem = true))

    startPageStatus(savedIn(Theme.dark, beforeHarbour), following) should not include "Harbour"
  }

  "A session saved in another theme" should "keep it, and say nothing" in {
    val root = savedIn(Theme.light, beforeHarbour)

    themesOf(root) shouldBe (Some("light"), Some("light"))
    startPageStatus(root) should not include "Harbour"
  }

  "A session saved in Dark since" should "keep it as the choice it is" in {
    val root = savedIn(Theme.dark, sinceHarbour)

    themesOf(root) shouldBe (Some("dark"), Some("dark"))
    startPageStatus(root) should not include "Harbour"
  }

  private def darkSlotOf(version: Int, lines: String*): String =
    val file = TestTemp.file("serenity-harbour-default", ".conf")
    Files.writeString(file, (s"config.version = $version" +: lines).mkString("", "\n", "\n"))
    ConfigManagerTestSupport
      .loadConfigResult(Some(file.toString), ConfigManagerTestSupport.linuxPlan)
      .config
      .themeFollowConfig
      .darkTheme

  "A config file written before" should "move its dark-mode theme only where it had no effect" in {
    darkSlotOf(6, "theme.follow_system = false", "theme.dark = dark") shouldBe "harbour-dark"
    darkSlotOf(6, "theme.follow_system = true", "theme.dark = dark") shouldBe "dark"
    darkSlotOf(6, "theme.follow_system = false", "theme.dark = graphite-dark") shouldBe "graphite-dark"
    darkSlotOf(ConfigVersion.Current.value, "theme.dark = dark") shouldBe "dark"
  }
