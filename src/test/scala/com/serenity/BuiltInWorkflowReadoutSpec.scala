package com.serenity

import com.serenity.config.AppConfig
import com.serenity.rope.Balance
import com.serenity.state.models.AppState
import com.serenity.ui.presets.{UiPreset, UiPresetDiff}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1c: the built-in workflows that read code turn the cursor readout on, the rest turn it off, whatever it was
  * before; how long the caret rests before it shows stays the person's own.
  */
class BuiltInWorkflowReadoutSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val readoutOn = Map(
    "Writing"       -> false,
    "Documentation" -> false,
    "Code"          -> true,
    "Compact"       -> false,
    "Review"        -> true
  )

  private def workflow(name: String): UiPreset = UiPreset.builtIn(name).getOrElse(fail(s"missing $name workflow"))

  private def applied(name: String, running: AppConfig): AppConfig =
    UiPreset.applyBuiltInWorkflowToState(workflow(name), AppState.initial(running)).persisted.config

  "Each built-in workflow" should "turn the readout on or off, from a running config with it off" in
    readoutOn.foreach { (name, on) =>
      withClue(name)(
        applied(name, AppConfig.conventional.withReadoutEnabled(false)).interfaceConfig.readout.enabled shouldBe on
      )
    }

  it should "turn the readout on or off, from a running config with it on" in
    readoutOn.foreach { (name, on) =>
      withClue(name)(
        applied(name, AppConfig.conventional.withReadoutEnabled(true)).interfaceConfig.readout.enabled shouldBe on
      )
    }

  it should "keep the person's own rest before the readout shows" in
    readoutOn.keys.foreach { name =>
      withClue(name)(
        applied(name, AppConfig.conventional.withReadoutRestMillis(1500L)).interfaceConfig.readout.restMillis shouldBe
          1500L
      )
    }

  "The Code workflow's review of changes" should "list the readout turning on" in {
    val changes = UiPresetDiff.changes(
      currentConfig = AppConfig.conventional,
      currentThemeName = "",
      currentHasDockedPanels = true,
      currentHasWorkspaceTree = false,
      preset = workflow("Code")
    )

    changes.map(_.key) should contain("ui.readout.enabled")
  }

  "The Writing workflow's review of changes" should "not list the readout, which stays off" in {
    val changes = UiPresetDiff.changes(
      currentConfig = AppConfig.conventional,
      currentThemeName = "",
      currentHasDockedPanels = true,
      currentHasWorkspaceTree = false,
      preset = workflow("Writing")
    )

    changes.map(_.key) should not contain "ui.readout.enabled"
  }
