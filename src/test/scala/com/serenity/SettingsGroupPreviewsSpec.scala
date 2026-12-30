package com.serenity

import com.serenity.command.*
import com.serenity.config.{AppConfig, ConfigFileFormat, ConfigRegistry}
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The dim rows previewing a selected settings group's children are switchable, and off unless turned on
  * (`ui.settings.group_previews`, the owner's default).
  */
class SettingsGroupPreviewsSpec extends AnyFlatSpec with Matchers:

  private val registry          = CommandRegistry.default
  private given CommandRegistry = registry

  private def settingsRunner(config: AppConfig): CommandRunner =
    CommandRunner.empty
      .activate(registry, config)
      .copy(surface =
        CommandRunnerSurface
          .Settings(drilled = Some(SettingsSurfaceState(SettingsPage.Group("settings-ui-presets", 2))))
      )

  private def shown(config: AppConfig): SettingsSurfaceState.PreviewRows =
    val runner = settingsRunner(config)
    SettingsSurfaceState.shownPreviewRows(runner, runner.submenuItems("settings-ui-presets"), 2)

  "Group previews" should "be off by default" in {
    AppConfig.conventional.surfaceConfig.settingsGroupPreviews shouldBe false
    shown(AppConfig.conventional).isEmpty shouldBe true
  }

  they should "show the selected group's children when turned on" in {
    shown(AppConfig.conventional.withSettingsGroupPreviews(true)).isEmpty shouldBe false
  }

  they should "follow a change of the setting while the runner is open" in {
    val opened = settingsRunner(AppConfig.conventional)

    opened.updateInputItems(AppConfig.conventional.withSettingsGroupPreviews(true)).groupPreviews shouldBe true
  }

  "ui.settings.group_previews" should "be a registered setting that reads back from the config file" in {
    val field = ConfigRegistry.fields.find(_.key == "ui.settings.group_previews").getOrElse(fail("not registered"))
    val parsed =
      ConfigFactory.parseString(ConfigFileFormat.render(AppConfig.conventional.withSettingsGroupPreviews(true)))

    field
      .readValue(AppConfig.conventional, parsed.getValue(field.key))
      .map(_.surfaceConfig.settingsGroupPreviews) shouldBe
      Some(true)
  }

  "The settings tree" should "offer the switch under Interface Layout" in {
    val runner = settingsRunner(AppConfig.conventional)

    runner.submenuItems("settings-interface-layout").map(_.id) should contain("settings-group-previews")
  }
