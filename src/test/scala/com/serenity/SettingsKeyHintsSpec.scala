package com.serenity

import com.serenity.command.{CommandRegistry, CommandRunner, CommandSurfaceItem, SettingsPage, SettingsSurfaceState}
import com.serenity.config.AppConfig
import com.serenity.state.models.SurfaceContent
import com.serenity.ui.layout.{LayoutRect, ResolvedSurfaceContent, SurfaceContentResolver, SurfaceRenderMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Settings key hints name what Enter and Esc actually do on the selected row: Enter's word follows the row's kind
  * and is left out where Enter does nothing, and Esc closes at the root but goes back inside a group.
  */
class SettingsKeyHintsSpec extends AnyFlatSpec with Matchers:

  given registry: CommandRegistry = CommandRegistry.default

  private val root =
    CommandRunner.empty.activate(registry, AppConfig.default.withShowAllSettingsRegardlessOfMode(true)).openSettings

  private def resolved(runner: CommandRunner, showKeyHints: Boolean): ResolvedSurfaceContent =
    SurfaceContentResolver.resolve(
      SurfaceContent.CommandPalette(runner),
      LayoutRect(0, 0, 90, 16),
      SurfaceRenderMode.Floating,
      showKeyHints = showKeyHints
    )

  private def hintRow(runner: CommandRunner): String =
    resolved(runner, showKeyHints = true).keyHintRow.map(_.plainText).getOrElse(fail("Expected a key-hint row"))

  private def footer(runner: CommandRunner): String =
    resolved(runner, showKeyHints = false).footer.map(_.plainText).getOrElse(fail("Expected a footer"))

  private val allGroups: List[CommandSurfaceItem.GroupItem] =
    def walk(groups: List[CommandSurfaceItem.GroupItem]): List[CommandSurfaceItem.GroupItem] =
      groups.flatMap(group =>
        group :: walk(group.children.collect { case child: CommandSurfaceItem.GroupItem => child })
      )
    walk(root.settingsGroups)

  /** The Settings surface drilled into the first group holding a row `matches` accepts, with that row selected. */
  private def selecting(kind: String)(matches: CommandSurfaceItem => Boolean): CommandRunner =
    allGroups.view
      .flatMap { group =>
        val index = root.submenuItems(group.id).indexWhere(matches)
        Option.when(index >= 0)(
          root.withDrilledSettingsSurface(SettingsSurfaceState(SettingsPage.Group(group.id, index)))
        )
      }
      .headOption
      .getOrElse(fail(s"No settings group holds a $kind row"))

  private def isBinding(item: CommandSurfaceItem): Boolean = item match
    case input: CommandSurfaceItem.InputItem => input.kind == CommandSurfaceItem.InputKind.Binding
    case _                                   => false

  private val optionRow  = selecting("option") { case _: CommandSurfaceItem.OptionItem => true; case _ => false }
  private val commandRow = selecting("command") { case _: CommandSurfaceItem.CommandItem => true; case _ => false }
  private val keyRow     = selecting("key")(isBinding)

  private val valueRow = selecting("value") {
    case input: CommandSurfaceItem.InputItem => !isBinding(input)
    case _                                   => false
  }

  "The Settings key hints" should "say Enter opens a group and Esc closes, at the root" in {
    hintRow(root) shouldBe "↑↓ move • Enter open • Esc close"
    footer(root) should startWith("↑↓ move • Enter open • Esc close • ")
  }

  it should "say Enter opens a search hit, and Esc still closes at the root" in {
    hintRow(root.updateSettingsSearch("corner")) shouldBe "↑↓ move • Enter open • Esc close"
  }

  it should "say Enter applies an option row, and Esc goes back inside a group" in {
    hintRow(optionRow) should startWith("↑↓ move • Enter apply • Esc back")
    footer(optionRow) should startWith("↑↓ move • Enter apply • Esc back • ")
  }

  it should "say Enter runs a command row" in {
    hintRow(commandRow) should startWith("↑↓ move • Enter run • Esc back")
    footer(commandRow) should startWith("↑↓ move • Enter run • Esc back • ")
  }

  it should "say Enter records a key row" in {
    hintRow(keyRow) should startWith("↑↓ move • Enter record • Esc back")
    footer(keyRow) should startWith("↑↓ move • Enter record • Esc back • ")
  }

  it should "leave Enter out on a value row not yet typed into, where it does nothing" in {
    hintRow(valueRow) should startWith("↑↓ move • Esc back")
    hintRow(valueRow) should not include "Enter"
    footer(valueRow) should startWith("↑↓ move • Esc back • ")
    footer(valueRow) should not include "Enter"
  }

  it should "say Enter saves and Esc cancels once the value row is typed into" in {
    val itemId = valueRow.settingsSurfaceItems.lift(valueRow.settingsSurfaceSelectedIndex).map(_.id).getOrElse(fail())
    hintRow(valueRow.withSubmenuEditingItem(itemId, "1")) shouldBe "Type to edit • Enter save • Esc cancel"
  }
