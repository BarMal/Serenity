package com.serenity.command

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ConfigFileFormat, ConfigRegistry}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `ui.palette.recent_count` caps the Recent section an empty query opens on (0 drops it), and an open command picker
  * counts its results as its runner says on every search.
  */
class PaletteRecentCountSpec extends AnyFlatSpec with Matchers:

  given Balance                   = Balance.default
  given registry: CommandRegistry = CommandRegistry.default

  private def withRecentCount(count: Int): AppConfig = AppConfig.conventional.withPaletteRecentCount(count)

  private val used  = registry.getAllCommands.filter(_.category != CommandCategory.Settings).take(6)
  private val usage = used.zipWithIndex.map((command, generation) => CommandId(command.name) -> (generation + 1)).toMap

  private def listedWithHistory(config: AppConfig): Vector[ListChoice] =
    val runner = CommandRunner.empty.activate(registry, config).copy(commandUsage = usage)
    CommandPicker.opened(runner, registry).items.toOption.map(_.items.toVector).getOrElse(Vector.empty)

  private def recent(listed: Vector[ListChoice]): Vector[ListChoice] =
    listed.takeWhile(_.section.contains(CommandPicker.Recent))

  "ui.palette.recent_count" should "be five by default" in {
    AppConfig.conventional.surfaceConfig.paletteRecentCount shouldBe 5
  }

  it should "cap the Recent section at that many of the most recently run commands" in {
    recent(listedWithHistory(withRecentCount(2))).map(_.action.name) shouldBe used.reverse.take(2).map(_.name).toVector
  }

  it should "drop the Recent section at 0, listing every command under its own section instead" in {
    val listed = listedWithHistory(withRecentCount(0))

    listed.flatMap(_.section) should not contain CommandPicker.Recent
    listed.map(_.action.name) should contain allElementsOf used.reverse.take(5).map(_.name)
  }

  it should "be a registered setting that reads back from the config file, refusing a count outside 0 to 10" in {
    val field = ConfigRegistry.fields.find(_.key == "ui.palette.recent_count").getOrElse(fail("not registered"))
    def read(text: String): Option[Int] =
      field
        .readValue(AppConfig.conventional, ConfigFactory.parseString(s"v = $text").getValue("v"))
        .map(_.surfaceConfig.paletteRecentCount)

    field
      .readValue(
        AppConfig.conventional,
        ConfigFactory.parseString(ConfigFileFormat.render(withRecentCount(3))).getValue(field.key)
      )
      .map(_.surfaceConfig.paletteRecentCount) shouldBe Some(3)
    read("0") shouldBe Some(0)
    read("10") shouldBe Some(10)
    read("11") shouldBe None
    read("-1") shouldBe None
  }

  it should "follow a change of the setting while the runner is open" in {
    CommandRunner.empty
      .activate(registry, AppConfig.conventional)
      .updateInputItems(withRecentCount(0))
      .recentCount shouldBe
      0
  }

  "The settings tree" should "offer the count as a number under Interface Layout, taking 0 to 10" in {
    val item = CommandRunner.empty
      .activate(registry, AppConfig.conventional)
      .submenuItems("settings-interface-layout")
      .collectFirst { case input: CommandSurfaceItem.InputItem if input.id == "palette-recent-count" => input }
      .getOrElse(fail("no palette-recent-count input"))

    item.currentValue shouldBe "5"
    item.kind shouldBe CommandSurfaceItem.InputKind.Numeric(decimal = false)
    item.parse("3") shouldBe
      Some(CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteRecentCount(3))))
    item.parse("11") shouldBe None
  }

  "A command picker" should "count its results as its runner says, on every search" in {
    val counting = CommandRunner.empty.activate(registry, AppConfig.conventional)
    val opened   = CommandPicker.opened(counting, registry)
    val quiet    = counting.updateInputItems(AppConfig.conventional.withPaletteResultCount(false))

    opened.countResults shouldBe true
    CommandPicker.searched(opened, quiet, registry).countResults shouldBe false
  }
