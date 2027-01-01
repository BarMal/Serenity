package com.serenity.command

import com.serenity.config.AppConfig
import com.serenity.state.models.SurfaceContent
import com.serenity.ui.layout.{LayoutRect, OverlayRowLayout, OverlayTone, SurfaceContentResolver, SurfaceRenderMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A settings search lists the settings themselves: exact names first (groups, then settings), then settings by name,
  * then settings by description, then the groups whose own name or hint matches. The palette and Settings agree.
  */
class SettingsSearchOrderSpec extends AnyFlatSpec with Matchers:

  given registry: CommandRegistry = CommandRegistry.default

  private val runner = CommandRunner.empty.activate(registry, AppConfig.conventional)

  private def settings(term: String): List[CommandSurfaceItem] =
    runner.openSettings.updateSettingsSearch(term).settingsSurfaceItems

  private def palette(term: String): List[CommandSurfaceItem] =
    runner.updateSearchTerm(term).visibleItems.filter {
      case _: CommandSurfaceItem.SettingSearchItem | _: CommandSurfaceItem.GroupItem => true
      case _                                                                         => false
    }

  private def words(text: String): List[String] = CommandRunnerSearch.normalizedSearchTerm(text).split(" ").toList
  private def normal(text: String): String      = CommandRunnerSearch.normalizedSearchTerm(text)

  private def leaves(items: List[CommandSurfaceItem]) = items.collect {
    case item: CommandSurfaceItem.SettingSearchItem => item
  }

  private def groups(items: List[CommandSurfaceItem]) = items.collect {
    case item: CommandSurfaceItem.GroupItem => item
  }

  "A one-word search" should "list the setting it names, not only the group it sits in" in {
    val found = settings("corner")

    found.headOption.exists(_.isInstanceOf[CommandSurfaceItem.SettingSearchItem]) shouldBe true
    leaves(found).map(_.targetItemId) should contain("ui-corner-radius")
  }

  it should "show a group only when the group's own name or hint matches" in
    groups(settings("corner")).foreach { group =>
      normal(s"${group.label} ${group.hint.getOrElse("")}") should include("corner")
    }

  "A search for a group's exact name" should "put that group first, above the settings" in {
    val found = settings("typography")

    found.headOption.map(_.id) shouldBe Some("settings-typography")
    leaves(found) should not be empty
  }

  "A search" should "list settings found by name before settings found only by their description" in
    List("cursor", "font", "scroll", "tab", "line").foreach { term =>
      val found    = leaves(settings(term))
      val byName   = found.indexWhere(leaf => !normal(leaf.label).contains(term))
      val lastName = found.lastIndexWhere(leaf => normal(leaf.label).contains(term))
      withClue(s"'$term': ${found.map(_.label)}") {
        if byName >= 0 then lastName should be < byName
      }
    }

  it should "list the settings before the groups that are not an exact name" in
    List("cursor", "font", "scroll", "corner").foreach { term =>
      val found    = settings(term)
      val lastLeaf = found.lastIndexWhere(_.isInstanceOf[CommandSurfaceItem.SettingSearchItem])
      val firstLoose = found.indexWhere {
        case group: CommandSurfaceItem.GroupItem => normal(group.label) != term
        case _                                   => false
      }
      withClue(s"'$term': ${found.map(_.id)}") {
        if firstLoose >= 0 then lastLeaf should be < firstLoose
      }
    }

  it should "list at most ten settings, and add the matching groups after them" in {
    val found = settings("font")

    leaves(found).size should be <= CommandRunnerSearch.MaximumSettingSearchResults
    groups(found) should not be empty
  }

  "A setting's id" should "count for less than its name" in {
    def item(id: String, label: String) =
      CommandSurfaceItem.InputItem(
        id = id,
        label = label,
        hint = "",
        currentValue = "",
        kind = CommandSurfaceItem.InputKind.FreeText,
        parse = _ => None,
        category = CommandCategory.Settings
      )
    def rank(candidate: CommandSurfaceItem.InputItem) =
      CommandRunnerSearch.settingSearchRank(
        CommandRunnerSearch.SettingHaystack.of(candidate, "Settings > Look"),
        "glow",
        List("glow")
      )

    val byName = rank(item("outline-thickness", "Glow Thickness")).getOrElse(fail("name not found"))
    val byId   = rank(item("glow-thickness", "Outline Thickness")).getOrElse(fail("id not found"))

    byName should be < byId
  }

  "A setting's path" should "not match a one-word search" in
    leaves(settings("look")).foreach { leaf =>
      withClue(leaf.label) {
        normal(s"${leaf.label} ${leaf.targetItemId} ${leaf.hint.getOrElse("")}") should include("look")
      }
    }

  it should "narrow a search of more words when one of them is in the setting's name" in {
    leaves(settings("look corner")).map(_.targetItemId) should contain("ui-corner-radius")
    leaves(settings("cursor colour")).headOption.map(_.label) shouldBe Some("Cursor Colour")
  }

  it should "not find a setting whose name holds none of the words" in
    leaves(settings("look advanced")).foreach { leaf =>
      withClue(leaf.label) {
        words(leaf.label).exists(Set("look", "advanced")) ||
        normal(s"${leaf.targetItemId} ${leaf.hint.getOrElse("")}")
          .split(" ")
          .exists(Set("look", "advanced")) shouldBe true
      }
    }

  "The palette" should "list the settings it finds in the same order as Settings" in
    List("corner", "typography", "cursor colour", "font").foreach { term =>
      withClue(term) {
        palette(term).map(_.id) shouldBe settings(term).map(_.id)
      }
    }

  "A setting found in Settings" should "read as its name, its path in grey, and its value at the right" in {
    val rows = SurfaceContentResolver
      .resolve(
        SurfaceContent.CommandPalette(runner.openSettings.updateSettingsSearch("corner")),
        LayoutRect(0, 0, 100, 20),
        SurfaceRenderMode.Floating
      )
      .rows
    val row = rows.find(_.plainText.contains("UI Corner Radius")).getOrElse(fail(rows.map(_.plainText).mkString("\n")))

    row.layout match
      case OverlayRowLayout.List(_, parts) =>
        parts.title.text shouldBe "UI Corner Radius"
        parts.description.map(segment => segment.text -> segment.tone) shouldBe Some(
          "Look > Advanced" -> OverlayTone.Muted
        )
        parts.trailing.map(_.tone) shouldBe Some(OverlayTone.Muted)
      case other => fail(s"expected a list row, got $other")
  }

  "A group's hint" should "match a search of more words only as a phrase" in {
    groups(settings("toggle line")).map(_.id) should not contain "settings-summon"
  }

  "A setting found only in its generated explanation" should "not be listed when a group matches" in {
    val found = settings("spell")

    groups(found).map(_.id) should contain("settings-language-tools")
    leaves(found).map(_.targetItemId).filter(_.startsWith("setting-editor.large_file")) shouldBe empty
  }

  "An id" should "count only for whole words, so a namespace does not answer for a word it starts with" in {
    leaves(settings("key")).map(_.targetItemId).filter(_.startsWith("keymap-command-runner-delete")) shouldBe empty
  }

  "A picker's choice" should "be found by its exact name" in {
    leaves(settings("markdown")).headOption.map(_.targetItemId) shouldBe Some("lang-markdown")
  }

  it should "not crowd the settings out of a search it only contains" in {
    val choice = "^(heading-h[1-6]-font|code-font|ui-font)-[0-9]+-.*".r
    leaves(settings("font")).map(_.targetItemId).filter(choice.matches) shouldBe empty
  }

  "A search whose settings fill every place" should "still list the groups named for it" in {
    groups(settings("font")).map(_.id) should contain allOf ("settings-code-font", "settings-ui-font")
  }

  "A generated setting's key" should "count only by its last part, the one the name comes from" in {
    leaves(settings("typography")).map(_.targetItemId).filter(_.contains("export.typography")) shouldBe empty
    leaves(settings("page margin")).map(_.targetItemId) should contain("setting-export.typography.margin")
  }
