package com.serenity.command

import com.serenity.config.{AppConfig, LaunchBehaviour}
import com.serenity.ui.presets.UiPreset
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The launch behaviour is chosen in Settings (#2422): Start Page or Last Session, the current one selected. */
class LaunchBehaviourSettingsSpec extends AnyFlatSpec with Matchers:

  private def intent(behaviour: LaunchBehaviour): CommandIntent =
    CommandIntent.Settings(SettingsIntent.General(GeneralSettingsIntent.SetLaunchBehaviour(behaviour)))

  "the launch option" should "offer the start page and the last session, with the current one selected" in {
    val selections =
      CommandRunnerOptionSelections.default(AppConfig.default.withLaunchBehaviour(LaunchBehaviour.LastSession))
    val item = CommandRunnerSettingsItems.launchBehaviourOptionItem(selections)

    item.id shouldBe "on-launch"
    item.label shouldBe "On Launch"
    item.options.map(_.label) shouldBe List("Start Page", "Last Session")
    item.options.map(_.intent) shouldBe List(intent(LaunchBehaviour.StartPage), intent(LaunchBehaviour.LastSession))
    item.options(item.selectedIndex).intent shouldBe intent(LaunchBehaviour.LastSession)
  }

  it should "start on the start page for the default config" in {
    CommandRunnerOptionSelections.default(AppConfig.default)("on-launch") shouldBe 0
  }

  it should "be a setting of its own, not one a UI preset holds" in {
    PresetSettingsEdit(intent(LaunchBehaviour.LastSession), UiPreset("Drafting", AppConfig.default)) shouldBe None
  }
