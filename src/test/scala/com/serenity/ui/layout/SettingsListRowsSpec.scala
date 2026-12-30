package com.serenity.ui.layout

import com.serenity.command.*
import com.serenity.config.{AppConfig, ListRowShape}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SettingsListRowsSpec extends AnyFlatSpec with Matchers:

  private val Shape = ListRowShape.TwoLine
  private val noop  = CommandIntent.Edit(EditIntent.Copy)

  private def partsOf(row: OverlayRow): ListRowParts =
    row.layout match
      case OverlayRowLayout.List(shape, parts) =>
        shape shouldBe Shape
        parts
      case other => fail(s"expected a list row, got $other")

  private def muted(text: String) = OverlaySegment(text, tone = OverlayTone.Muted)

  "A settings group row" should "put the group's hint beneath its name" in {
    val parts = partsOf(CommandPaletteContentResolver.groupRow("Editor", Some("Text and gutter"), false, Shape))

    parts shouldBe ListRowParts(OverlaySegment("Editor"), Some(muted("Text and gutter")), None)
  }

  "A toggle row" should "put the explanation beneath its name and its state trailing" in {
    val toggle = CommandSurfaceItem.ToggleItem(
      "wrap",
      "Line wrap",
      checked = true,
      CommandCategory.View,
      hint = Some("Soft-wrap long lines")
    )
    val parts = partsOf(CommandPaletteContentResolver.toggleRow(toggle, checked = true, selected = false, Shape))

    parts shouldBe ListRowParts(
      OverlaySegment("Line wrap"),
      Some(muted("Soft-wrap long lines")),
      Some(OverlaySegment("On"))
    )
    partsOf(CommandPaletteContentResolver.toggleRow(toggle, checked = false, selected = false, Shape)).trailing shouldBe
      Some(OverlaySegment("Off"))
  }

  "An option row" should "put the explanation beneath its name and the chosen option trailing" in {
    val option = CommandSurfaceItem.OptionItem(
      "density",
      "Density",
      List(CommandOption("Compact", noop), CommandOption("Comfortable", noop)),
      selectedIndex = 1,
      CommandCategory.Settings,
      hint = Some("How much room rows take")
    )
    val parts = partsOf(CommandPaletteContentResolver.optionRow(option, selected = false, Shape))

    parts shouldBe ListRowParts(
      OverlaySegment("Density"),
      Some(muted("How much room rows take")),
      Some(OverlaySegment("Comfortable"))
    )
  }

  "An input row" should "put the explanation and default beneath its name and the value trailing" in {
    val parts = partsOf(CommandPaletteContentResolver.settingsInputRow(fontSize, selected = false, None, Shape))

    parts shouldBe ListRowParts(
      OverlaySegment("Font size"),
      Some(muted("Points for the editor font (default: 14)")),
      Some(OverlaySegment("16"))
    )
  }

  it should "show the text being edited as its value, plain and not selection-filled, with the caret at its end" in {
    val row   = CommandPaletteContentResolver.settingsInputRow(fontSize, selected = true, Some("18"), Shape)
    val parts = partsOf(row)

    parts.trailing.map(_.text) shouldBe Some("18")
    parts.trailing.map(_.selected) shouldBe Some(false)
    row.cursorColumn shouldBe Some(row.plainText.length)
  }

  it should "mark a value out of bounds as an error" in {
    val parts = partsOf(CommandPaletteContentResolver.settingsInputRow(fontSize, selected = true, Some("999"), Shape))

    parts.trailing.map(_.tone) shouldBe Some(OverlayTone.Error)
    parts.trailing.map(_.selected) shouldBe Some(false)
  }

  "The contextual toolbar's input row" should "keep its columns" in {
    CommandPaletteContentResolver.inputRow(fontSize, selected = false, None).layout shouldBe OverlayRowLayout.Columns
  }

  "A settings search result" should "put its path beneath its name, without the Settings root, and its value trailing" in {
    val hit = CommandSurfaceItem.SettingSearchItem(
      "hit",
      "editor",
      "line-numbers",
      "Line numbers",
      "Settings > Editor > Gutter",
      Some("On"),
      "user",
      CommandCategory.Settings
    )
    val parts = partsOf(CommandPaletteContentResolver.settingSearchRow(hit, selected = false, Shape))

    parts shouldBe ListRowParts(OverlaySegment("Line numbers"), Some(muted("Editor > Gutter")), Some(muted("On  user")))
  }

  private lazy val fontSize = CommandSurfaceItem.InputItem(
    "font-size",
    "Font size",
    "Points for the editor font",
    "16",
    CommandSurfaceItem.InputKind.Numeric(decimal = false),
    text => text.toIntOption.filter(_ < 100).map(_ => noop),
    CommandCategory.Settings,
    defaultValue = Some("14")
  )

  "The settings surface's key hints" should "be muted, as the picker's are" in {
    val runner = CommandRunner.empty
      .activate(CommandRegistry.default, AppConfig.default)
      .copy(surface = CommandRunnerSurface.Settings())

    val hints = CommandRunnerSurfaceComposition
      .forRunner(runner, LayoutRect(0, 0, 60, 20), 0.0, 1, showKeyHints = true)
      .paintBoxes
      .filter(_.text.exists(_.contains("↑↓ move")))

    hints should not be empty
    hints.map(_.tone).distinct shouldBe List(OverlayTone.Muted)
  }

  "The settings breadcrumb" should "draw its parents muted and the current group plain, none of them selected" in {
    val header = CommandPaletteContentResolver.breadcrumbHeader(List("Settings", "Look", "Interface Layout"), None)

    header.segments.map(_.text) shouldBe List("Settings >", "Look >", "Interface Layout")
    header.segments.map(_.tone) shouldBe List(OverlayTone.Muted, OverlayTone.Muted, OverlayTone.Normal)
    header.segments.map(_.selected).distinct shouldBe List(false)
  }

  it should "show the search term as plain text, without a selection fill" in {
    val header = CommandPaletteContentResolver.breadcrumbHeader(List("Settings"), Some("density"))

    header.segments.lastOption shouldBe Some(OverlaySegment("density"))
    header.cursorColumn shouldBe Some(header.plainText.length)
  }

