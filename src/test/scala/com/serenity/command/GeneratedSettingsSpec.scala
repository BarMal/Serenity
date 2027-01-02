package com.serenity.command

import cats.effect.unsafe.implicits.global
import com.serenity.StateManagerTestSupport
import com.serenity.config.*
import com.serenity.config.AppConfigOps.*
import com.serenity.frontend.FrontendCapabilities
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.reducers.SettingsPreviewReducer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The rows made from the config registry. That every setting has one is `SettingsCoverageSpec`'s. */
class GeneratedSettingsSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private given registry: CommandRegistry = CommandRegistry.default

  private def runner(config: AppConfig = AppConfig.default): CommandRunner =
    CommandRunner.empty.activate(registry, config.withShowAllSettingsRegardlessOfMode(true))

  private def groupsIn(items: List[CommandSurfaceItem]): List[CommandSurfaceItem.GroupItem] =
    items.collect { case group: CommandSurfaceItem.GroupItem => group :: groupsIn(group.children) }.flatten

  private def isGenerated(item: CommandSurfaceItem): Boolean = item.id.startsWith("setting-")

  private def row(key: String, config: AppConfig = AppConfig.default): CommandSurfaceItem =
    groupsIn(runner(config).settingsGroups)
      .flatMap(_.children)
      .find(_.id == CommandRunnerSettingsGenerated.rowId(key))
      .getOrElse(fail(s"no row for $key"))

  private def option(key: String, config: AppConfig = AppConfig.default): CommandSurfaceItem.OptionItem =
    row(key, config) match
      case item: CommandSurfaceItem.OptionItem => item
      case other                               => fail(s"$key is not an option row: $other")

  private def input(key: String, config: AppConfig = AppConfig.default): CommandSurfaceItem.InputItem =
    row(key, config) match
      case item: CommandSurfaceItem.InputItem => item
      case other                              => fail(s"$key is not an input row: $other")

  private def sets(key: String, text: String): Some[CommandIntent] =
    Some(CommandIntent.Settings(SettingsIntent.Registered(key, text)))

  "A generated row" should "be for a registered setting, listed once, that the config file explains" in {
    val keys = GeneratedSettings.all.map(_.key)

    keys.distinct shouldBe keys
    keys.filterNot(ConfigRegistry.writtenKeys.contains) shouldBe empty
    keys.filter(ConfigFileFormat.docFor(_).forall(_.isEmpty)) shouldBe empty
  }

  it should "come after the rows its group already had" in {
    val groups     = groupsIn(runner().settingsGroups).filter(_.children.exists(isGenerated))
    val madeGroups = GeneratedSettings.groups.map(_.id).toSet

    groups.size should be > GeneratedSettings.groups.size
    groups.foreach { group =>
      withClue(s"${group.id}: ") {
        val fromFirst = group.children.dropWhile(item => !isGenerated(item))
        fromFirst.filterNot(item => isGenerated(item) || madeGroups.contains(item.id)) shouldBe empty
      }
    }
  }

  it should "not have the label of another row in its group" in
    groupsIn(runner().settingsGroups).filter(_.children.exists(isGenerated)).foreach { group =>
      val labels = group.children.map(CommandRunnerSearch.itemLabel)
      withClue(s"${group.id}: ")(labels.distinct shouldBe labels)
    }

  it should "offer on and off for a toggle, with the current one selected" in {
    option("editor.scrollbar").options.map(_.label) shouldBe List("On", "Off")
    val on = AppConfig.default.withNoticeAccentBar(true)

    option("notices.accent_bar", on).selectedOption shouldBe "On"
    option("notices.accent_bar", on.withNoticeAccentBar(false)).selectedOption shouldBe "Off"
  }

  it should "offer a choice's values in words" in {
    val dialog = option("editor.cursor.offscreen_surfaces")

    dialog.options.map(_.label) shouldBe List("Reveal Cursor", "Summon Cursor", "Clamp")
    dialog.options.map(_.intent).map(Some(_)) shouldBe
      List("reveal-cursor", "summon-cursor", "clamp").map(sets("editor.cursor.offscreen_surfaces", _))
  }

  it should "offer Auto first for a setting that can be left unset" in {
    val underline = option("headings.h2.underline")

    underline.options.map(_.label) shouldBe List("Auto", "On", "Off")
    underline.selectedOption shouldBe "Auto"
  }

  it should "take a number only within its range, and say what the range is" in {
    val strength = input("ui.diagnostic_highlight_blend_weight")

    strength.hint should include("0.0 to 1.0")
    strength.parse("0.5") shouldBe sets("ui.diagnostic_highlight_blend_weight", "0.5")
    strength.isOutOfBounds("1.5") shouldBe true
  }

  it should "refuse a number the setting would pull back to its bound" in {
    val window = input("ui.command_runner.cursor_peek.tap_window_ms")

    window.parse("300") should not be empty
    window.isOutOfBounds("1") shouldBe true
    window.isOutOfBounds("999999") shouldBe true
  }

  it should "show a wrong colour as an error while it is typed" in {
    val colour = input("editor.cursor.active_color")

    colour.currentValue shouldBe "auto"
    colour.isOutOfBounds("#12zz") shouldBe true
    colour.parse("#102030") shouldBe sets("editor.cursor.active_color", "#102030")
    colour.parse("auto") shouldBe sets("editor.cursor.active_color", "")
  }

  it should "go back to its default when told to" in {
    val default = AppConfig.default.interfaceConfig.readout.restMillis.toString

    input("ui.readout.rest_ms").parseOrDefault("default") shouldBe sets("ui.readout.rest_ms", default)
  }

  private def choose(manager: StateManager, key: String, text: String): AppConfig =
    val intent = CommandIntent.Settings(SettingsIntent.Registered(key, text))
    manager.applyIntent(intent)
    manager.getCurrentState.unsafeRunSync().persisted.config

  extension (manager: StateManager)
    private def applyIntent(intent: CommandIntent): Unit =
      manager.executeCommand(Command.typed("setting", "setting", intent, CommandCategory.Settings)).unsafeRunSync()

  "Choosing a generated value" should "change that setting and nothing else" in {
    val manager = createStateManager("GeneratedSettingsSpec", initialConfig = AppConfig.default)

    choose(manager, "notices.tint", "strong") shouldBe AppConfig.default.withNoticeTint(NoticeTint.Strong)
  }

  it should "change nothing for a value the setting does not take" in {
    val manager = createStateManager("GeneratedSettingsSpec", initialConfig = AppConfig.default)

    choose(manager, "notices.tint", "loud") shouldBe AppConfig.default
  }

  "A generated value" should "be previewed, unless it takes a restart to show" in {
    def previewed(key: String): Boolean =
      SettingsPreviewReducer.isPreviewable(CommandIntent.Settings(SettingsIntent.Registered(key, "")))

    previewed("ui.start_page") shouldBe true
    previewed("notices.tint") shouldBe true
    previewed("ui.file_dialog") shouldBe false
    previewed("startup.warm_up") shouldBe false
  }

  private def found(term: String): List[String] =
    runner().updateSearchTerm(term).visibleItems.collect { case hit: CommandSurfaceItem.SettingSearchItem => hit.label }

  "Searching" should "find a generated setting by its label" in {
    found("paper size").headOption shouldBe Some("Paper Size")
    found("notice tint").headOption shouldBe Some("Notice Tint")
  }

  it should "list the rows a group already had before a generated one" in {
    val labels = found("font size")

    labels should contain("Export Font Size")
    labels.takeWhile(_ != "Export Font Size") should contain allOf ("Code Font Size", "Prose Font Size", "UI Font Size")
  }

  it should "look in a generated setting's explanation only when nothing else is found" in {
    found("curly quotes") shouldBe List("Smart Punctuation")
    found("open file") should not contain "Explorer Opens On"
  }

  "A setting with no effect in a terminal" should "have no row there" in {
    val terminal = CommandRunner.empty.activate(
      registry,
      AppConfig.default,
      capabilities = FrontendCapabilities.tui()
    )
    val ids = groupsIn(terminal.settingsGroups).flatMap(_.children).map(_.id)

    ids should not contain CommandRunnerSettingsGenerated.rowId("ui.menu_bar_letters")
    ids should contain(CommandRunnerSettingsGenerated.rowId("ui.start_page"))
  }
