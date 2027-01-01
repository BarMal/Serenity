package com.serenity.state.manager

import com.serenity.command.CommandRegistry
import com.serenity.config.AppConfig
import com.serenity.config.AppConfigOps.*
import com.serenity.keystroke.events.ToggleCommandRunner
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.AppEventReducer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A config change reaches the runner an open command picker searches with, so the picker follows palette settings --
  * its count, headings, recent count -- without being reopened.
  */
class OpenCommandPickerConfigSpec extends AnyFlatSpec with Matchers:

  given Balance                   = Balance.default
  given registry: CommandRegistry = CommandRegistry.default

  "An open command picker" should "follow a change of the palette settings" in {
    val open    = AppEventReducer.reduce(ToggleCommandRunner, AppState.initial, registry).state
    val changed = AppConfig.conventional.withPaletteResultCount(false).withPaletteRecentCount(0)
    val after   = ConfigTransitions.withUpdatedRunnerConfig(open, changed)
    val picker = after.modalSurface
      .map(_.content)
      .collect { case SurfaceContent.ModalWorkflow(Modal.ListPicker(p)) if p.isCommandPicker => p }
      .getOrElse(fail("the picker closed"))
    val runner = picker.source.collect { case PickerSource.Commands(r, _) => r }.getOrElse(fail("no runner"))

    picker.countResults shouldBe false
    runner.resultCount shouldBe false
    runner.recentCount shouldBe 0
  }
