package com.serenity

import com.serenity.command.{CommandPicker, CommandRegistry, CommandRunner}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ConfigFileFormat, ConfigRegistry}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The command picker underlines the letters of each label its query matched (`ui.palette.underline_matches`, on unless
  * turned off) -- only the label, and only where the label is what matched.
  */
class PaletteMatchUnderlineSpec extends AnyFlatSpec with Matchers:

  given Balance                   = Balance.default
  given registry: CommandRegistry = CommandRegistry.default

  private def searched(query: String, config: AppConfig = AppConfig.conventional): ListPicker =
    val opened = CommandPicker.opened(CommandRunner.empty.activate(registry, config), registry)
    ListPickerSearch.refreshed(opened.copy(query = Some(TextField.of(query))), AppState.initial)

  private def choice(picker: ListPicker, label: String): ListChoice =
    picker.items.toOption.flatMap(_.items.find(_.label == label)).getOrElse(fail(s"no $label"))

  "A command picker choice" should "carry the label letters its query matched" in {
    choice(searched("sa"), "Save").matched shouldBe Vector(0, 1)
  }

  it should "carry none before anything is typed" in {
    choice(searched(""), "Save").matched shouldBe empty
  }

  it should "carry none when the setting is off" in {
    choice(searched("sa", AppConfig.conventional.withPaletteUnderlineMatches(false)), "Save").matched shouldBe empty
  }

  "The picker's list row" should "hand the matched letters to its title, and only its title" in {
    val picker = searched("sa")
    val plan = ModalSurfaceComposition
      .forModal(Modal.ListPicker(picker), LayoutRect(0, 0, 80, 30), 1)
      .getOrElse(fail("expected a composition"))
    val saveRow = plan.paintBoxes
      .collectFirst {
        case SurfacePaintBox(layout = SurfacePaintLayout.List(_, parts)) if parts.title.text == "Save" => parts
      }
      .getOrElse(fail("no Save row"))

    saveRow.title.underlined shouldBe Vector(0, 1)
    saveRow.description.map(_.underlined) shouldBe Some(Vector.empty)
    saveRow.trailing.map(_.underlined).getOrElse(Vector.empty) shouldBe empty
  }

  "ui.palette.underline_matches" should "be on by default" in {
    AppConfig.conventional.surfaceConfig.paletteUnderlineMatches shouldBe true
  }

  it should "be a registered setting that reads back from the config file" in {
    val field  = ConfigRegistry.fields.find(_.key == "ui.palette.underline_matches").getOrElse(fail("not registered"))
    val off    = AppConfig.conventional.withPaletteUnderlineMatches(false)
    val parsed = ConfigFactory.parseString(ConfigFileFormat.render(off))

    field
      .readValue(AppConfig.conventional, parsed.getValue(field.key))
      .map(_.surfaceConfig.paletteUnderlineMatches) shouldBe Some(false)
  }

  it should "follow a change of the setting while the runner is open" in {
    val runner = CommandRunner.empty.activate(registry, AppConfig.conventional)

    runner.updateInputItems(AppConfig.conventional.withPaletteUnderlineMatches(false)).underlineMatches shouldBe false
  }

  "The settings tree" should "offer the switch under Interface Layout" in {
    val runner = CommandRunner.empty.activate(registry, AppConfig.conventional)

    runner.submenuItems("settings-interface-layout").map(_.id) should contain("palette-underline-matches")
  }
