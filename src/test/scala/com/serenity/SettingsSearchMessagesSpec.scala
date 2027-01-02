package com.serenity

import com.serenity.command.{CommandRegistry, CommandRunner}
import com.serenity.config.AppConfig
import com.serenity.state.models.SurfaceContent
import com.serenity.ui.layout.{
  CommandRunnerSurfaceComposition,
  LayoutRect,
  OverlayTone,
  ResolvedSurfaceContent,
  SurfaceContentResolver,
  SurfaceRenderMode
}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the Settings surface says when there is nothing to show or nothing to change: a search that finds nothing says
  * so, as the palette's does, and the key hints offer Left/Right only on a page with a row they can change.
  */
class SettingsSearchMessagesSpec extends AnyFlatSpec with Matchers:

  given registry: CommandRegistry = CommandRegistry.default

  private val runner = CommandRunner.empty.activate(registry, AppConfig.conventional)

  private def resolved(shown: CommandRunner): ResolvedSurfaceContent =
    SurfaceContentResolver.resolve(
      SurfaceContent.CommandPalette(shown),
      LayoutRect(0, 0, 90, 14),
      SurfaceRenderMode.Floating,
      showKeyHints = true
    )

  "A Settings search that finds nothing" should "say so in place of an empty list" in {
    val rows = resolved(runner.openSettings.updateSettingsSearch("zzqx")).rows.map(_.plainText)

    rows shouldBe List("No matching settings")
  }

  it should "say so, muted, on a surface that lays it out in pixels too" in {
    val boxes = CommandRunnerSurfaceComposition
      .forRunner(runner.openSettings.updateSettingsSearch("zzqx"), LayoutRect(0, 0, 90, 14), 0.0, 1, true)
      .paintBoxes
    val notice = boxes.find(_.text.contains("No matching settings")).getOrElse(fail("no notice"))

    notice.segments.map(_.tone) shouldBe List(OverlayTone.Muted)
  }

  it should "list what it finds as before when it finds something" in {
    resolved(runner.openSettings.updateSettingsSearch("corner")).rows.map(_.plainText) should not contain
      "No matching settings"
  }

  "A Settings search too short to run" should "keep listing the groups rather than say nothing matches" in {
    val unsearched = resolved(runner.openSettings).rows.map(_.plainText)

    for query <- List("l", "lo") do
      withClue(s"query '$query': ") {
        resolved(runner.openSettings.updateSettingsSearch(query)).rows.map(_.plainText) shouldBe unsearched
      }
  }

  it should "offer the same groups to pick from" in {
    val searched = runner.openSettings.updateSettingsSearch("lo")

    searched.settingsSurfaceItems shouldBe searched.settingsGroups
  }

  "The Settings key hints" should "leave out Left/Right on a page where no row can change" in {
    resolved(runner.openSettings).keyHintRow.map(_.plainText) shouldBe Some("↑↓ move • Enter open • Esc close")
  }

  it should "offer Left/Right on a page with a row they change" in {
    val layout =
      runner.openSettingsAt("settings-interface-layout", Some("palette-section-headings"), "section headings")

    resolved(layout).keyHintRow.map(_.plainText) shouldBe Some("↑↓ move • Enter apply • Esc back • ←→ change")
  }
