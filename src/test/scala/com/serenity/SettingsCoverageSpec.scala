package com.serenity

import scala.concurrent.duration.DurationInt

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.command.*
import com.serenity.config.*
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every setting the config file has can be reached from Settings.
  *
  * What a row is for is not looked up but tried: each value a row offers is chosen as a user would choose it, and the
  * key that changed is the one the row sets. A value that moves several settings at once is not a row for any of them,
  * unless [[movesOthers]] says which one is its own.
  */
class SettingsCoverageSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  /** Settings with no row, and why. */
  private val withoutRow: Map[String, String] = Map(
    "typography.previous_sizes"         -> "what Undo Font Size goes back to, not a choice",
    "window.preferred.width"            -> "recorded by the window as it is resized",
    "window.preferred.height"           -> "recorded by the window as it is resized",
    "ui.command_runner.visible_rows"    -> "Interface Density governs it (#1046)",
    "ui.command_runner.item_gap_rows"   -> "Interface Density governs it (#1046)",
    "ui.command_runner.cursor_gap_rows" -> "Interface Density governs it (#1046)"
  )

  /** Rows whose setting brings others with it, and the key that is the row's own. */
  private val movesOthers: Map[String, String] = Map("ui-layout" -> "ui.layout")

  /** Written along with a font size, so it says nothing about which setting a row is for. */
  private val written = Set("typography.previous_sizes")

  /** Texts to type into an input row, of every spelling a setting accepts. Two of each, as one may be the value now. */
  private val samples: List[String] = List(
    "3",
    "4",
    "12",
    "14",
    "0.4",
    "0.5",
    "1.2",
    "1.3",
    "250",
    "300",
    "2000",
    "2500",
    "20000",
    "30000",
    "#102030",
    "#203040",
    "alpha",
    "beta",
    "en-US",
    "en-GB,fr",
    "12cells",
    "13cells",
    "y",
    "z",
    "enter",
    "tab",
    "ctrl+alt",
    "ctrl+shift",
    "false",
    "true",
    "paper-light",
    "dark"
  )

  private def leaves(items: List[CommandSurfaceItem]): List[CommandSurfaceItem] =
    items.flatMap {
      case group: CommandSurfaceItem.GroupItem => leaves(group.children)
      case leaf                                => List(leaf)
    }

  private def offered(item: CommandSurfaceItem): List[CommandIntent] =
    item match
      case option: CommandSurfaceItem.OptionItem   => option.options.map(_.intent)
      case input: CommandSurfaceItem.InputItem     => samples.flatMap(input.parse).distinct
      case command: CommandSurfaceItem.CommandItem => List(command.command.intent)
      case _                                       => Nil

  private def setsOneValue(intent: CommandIntent): Boolean =
    intent match
      case CommandIntent.Settings(SettingsIntent.General(general)) =>
        general match
          case GeneralSettingsIntent.SaveConfig | GeneralSettingsIntent.ResetSettings |
              GeneralSettingsIntent.OpenSettings | GeneralSettingsIntent.OpenSettingsAt(_, _, _) =>
            false
          case _ => true
      case CommandIntent.Theme(ThemeIntent.ApplyTheme(_))                             => false
      case CommandIntent.Settings(_) | CommandIntent.View(_) | CommandIntent.Theme(_) => true
      case _                                                                          => false

  private def configOf(manager: StateManager): AppConfig =
    manager.getCurrentState.unsafeRunSync().persisted.config

  private def changedKeys(before: AppConfig, after: AppConfig): Set[String] =
    ConfigRegistry.fields
      .filter(field => field.setting(before) != field.setting(after))
      .map(_.key)
      .toSet -- written

  /** The key `item` sets, found by choosing its values until one of them changes something. An input is then given its
    * value back: a key taken by one row is refused to the next.
    */
  private def keySetBy(manager: StateManager, item: CommandSurfaceItem): Option[String] =
    val found = offered(item)
      .filter(setsOneValue)
      .to(LazyList)
      .map(intent => choose(manager, item, intent))
      .collectFirst {
        case changed if movesOthers.get(item.id).exists(changed.contains) => movesOthers(item.id)
        case changed if changed.sizeIs == 1                               => changed.head
      }
    item match
      case input: CommandSurfaceItem.InputItem if found.isDefined =>
        input.parse(input.currentValue).foreach(choose(manager, input, _))
      case _ => ()
    found

  /** Chooses `intent` as the row would, and says which keys that changed. It waits for the change alone: a setting that
    * needs a restart also shows a notice, and the command is done only once that has gone.
    */
  private def choose(manager: StateManager, item: CommandSurfaceItem, intent: CommandIntent): Set[String] =
    val before  = configOf(manager)
    val chosen  = manager.executeCommand(Command.typed(item.id, item.id, intent, CommandCategory.Settings))
    val changed = (IO.sleep(2.millis) >> manager.getCurrentState.map(_.persisted.config)).iterateUntil(_ != before)
    IO.race(chosen, changed).unsafeRunSync()
    changedKeys(before, configOf(manager))

  /** A setting with a single value so far leaves nothing to choose; a second one makes it need a row. */
  private def hasAlternatives(field: ConfigField[?]): Boolean =
    field.codec.kind match
      case SettingKind.Choice(values) => values.sizeIs > 1
      case _                          => true

  private lazy val reached: Set[String] =
    val config                      = AppConfig.default.withShowAllSettingsRegardlessOfMode(true)
    val manager                     = createStateManager("SettingsCoverageSpec", initialConfig = config)
    given registry: CommandRegistry = CommandRegistry.default
    // A preset's page edits the preset, not the config.
    val rows = leaves(
      CommandRunner.empty.activate(registry, config).settingsGroups.filterNot(_.id == "settings-ui-presets")
    )
    rows.flatMap(keySetBy(manager, _)).toSet

  "Settings" should "have a row for every setting in the config file" in {
    val missing = ConfigRegistry.fields
      .filter(hasAlternatives)
      .map(_.key)
      .filterNot(reached.contains)
      .filterNot(withoutRow.contains)

    withClue(s"${missing.size} settings have no row:\n${missing.mkString("\n")}\n")(missing shouldBe empty)
  }

  it should "leave out only settings that exist and have no row" in {
    withoutRow.keySet.filterNot(ConfigRegistry.writtenKeys.contains) shouldBe empty
    withoutRow.keySet.intersect(reached) shouldBe empty
  }
