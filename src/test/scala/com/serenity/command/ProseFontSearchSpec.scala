package com.serenity.command

import com.serenity.config.{AppConfig, AppMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The words people use for the typeface of prose -- prose, body, text, writing, serif, typeface -- find the Prose Font
  * setting first, in Settings and in the palette, rather than a font size, a drop cap or one of its own typefaces.
  */
class ProseFontSearchSpec extends AnyFlatSpec with Matchers:

  given registry: CommandRegistry = CommandRegistry.default

  private val runner = CommandRunner.empty.activate(registry, AppConfig.conventional.withAppMode(AppMode.Prose))

  private def settings(term: String): List[CommandSurfaceItem] =
    runner.openSettings.updateSettingsSearch(term).settingsSurfaceItems

  private def palette(term: String): List[CommandSurfaceItem] =
    runner.updateSearchTerm(term).visibleItems.filter {
      case _: CommandSurfaceItem.SettingSearchItem | _: CommandSurfaceItem.GroupItem => true
      case _                                                                         => false
    }

  /** The Prose Font group, or the Text Font setting inside it. */
  private def isProseFont(item: CommandSurfaceItem): Boolean =
    item match
      case group: CommandSurfaceItem.GroupItem        => group.id == "settings-prose-font"
      case leaf: CommandSurfaceItem.SettingSearchItem => leaf.targetItemId == "text-font"
      case _                                          => false

  private val words = List("prose font", "body font", "writing font", "serif font", "prose typeface")

  "A search in the words people use for the prose typeface" should "list the Prose Font setting first in Settings" in {
    val missed = words.filterNot(term => settings(term).headOption.exists(isProseFont))

    withClue(words.map(term => s"$term -> ${settings(term).headOption.map(_.id)}").mkString("; "))(missed shouldBe Nil)
  }

  it should "list it first among the palette's settings too" in {
    val missed = words.filterNot(term => palette(term).headOption.exists(isProseFont))

    withClue(words.map(term => s"$term -> ${palette(term).headOption.map(_.id)}").mkString("; "))(missed shouldBe Nil)
  }

  "A search for the setting's own name" should "list the setting above its own typefaces" in {
    val found = settings("text font")

    withClue(found.take(3).map(_.id).mkString(", "))(found.headOption.exists(isProseFont) shouldBe true)
  }
