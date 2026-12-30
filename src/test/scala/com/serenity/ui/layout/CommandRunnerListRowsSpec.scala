package com.serenity.ui.layout

import com.serenity.command.*
import com.serenity.config.{AppConfig, InterfaceDensity, ListRowShape, ListRows}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CommandRunnerListRowsSpec extends AnyFlatSpec with Matchers:

  private val copy =
    Command.typed("copy-selection", "Copy the selection", CommandIntent.Edit(EditIntent.Copy), label = "Copy")

  private def paletteRunner(config: AppConfig, searchTerm: String = "", bindings: Map[String, String] = Map.empty) =
    CommandRunner.empty
      .activate(CommandRegistry(List(copy)), config)
      .copy(
        surface =
          CommandRunnerSurface.Palette(CommandPaletteState(searchTerm = searchTerm, filteredCommands = List(copy))),
        commandBindings = bindings
      )

  private def itemBoxes(runner: CommandRunner, itemTargetRows: Int) =
    CommandRunnerSurfaceComposition
      .forRunner(
        runner,
        LayoutRect(0, 0, 60, 16),
        itemGapRows = 0.0,
        itemTargetRows = itemTargetRows,
        showKeyHints = false
      )
      .paintBoxes
      .filter(_.focusId.isDefined)

  "CommandRunner.activate" should "take its list row shape from ui.list_rows and the density" in {
    paletteRunner(AppConfig.default).listRowShape shouldBe ListRowShape.TwoLine
    paletteRunner(AppConfig.default.withInterfaceDensity(InterfaceDensity.Compact)).listRowShape shouldBe
      ListRowShape.OneLine
    paletteRunner(
      AppConfig.default.withInterfaceDensity(InterfaceDensity.Compact).withListRows(ListRows.TwoLine)
    ).listRowShape shouldBe ListRowShape.TwoLine
    paletteRunner(AppConfig.default.withListRows(ListRows.OneLine)).listRowShape shouldBe ListRowShape.OneLine
  }

  "a palette command row" should "be a list row with the label as title and the description beneath" in {
    val box = itemBoxes(paletteRunner(AppConfig.default), itemTargetRows = 2).headOption.getOrElse(fail("no item"))

    box.layout shouldBe SurfacePaintLayout.List(
      ListRowShape.TwoLine,
      ListRowParts(
        title = OverlaySegment("Copy"),
        description = Some(OverlaySegment("Copy the selection", tone = OverlayTone.Muted)),
        trailing = None
      )
    )
  }

  it should "move the category out of the title into the muted trailing part while searching, before the binding" in {
    val runner = paletteRunner(AppConfig.default, searchTerm = "co", bindings = Map("copy-selection" -> "Ctrl+C"))
    val box    = itemBoxes(runner, itemTargetRows = 2).headOption.getOrElse(fail("no item"))

    box.layout match
      case SurfacePaintLayout.List(_, parts) =>
        parts.title.text shouldBe "Copy"
        parts.trailing.map(_.text) shouldBe Some("Edit  Ctrl+C")
        parts.trailing.map(_.tone) shouldBe Some(OverlayTone.Muted)
      case other => fail(s"expected a list row, got $other")
  }

  it should "be one-line at Compact under auto" in {
    val runner = paletteRunner(AppConfig.default.withInterfaceDensity(InterfaceDensity.Compact))
    val box    = itemBoxes(runner, itemTargetRows = 1).headOption.getOrElse(fail("no item"))

    box.layout match
      case SurfacePaintLayout.List(shape, _) => shape shouldBe ListRowShape.OneLine
      case other                             => fail(s"expected a list row, got $other")
  }

  "a two-line row's paint box" should "span both of its cells, so the selection tint covers the whole row" in {
    val box = itemBoxes(paletteRunner(AppConfig.default), itemTargetRows = 2).headOption.getOrElse(fail("no item"))

    box.rect.height shouldBe 2.0
  }

  "a one-line row's paint box" should "stay one cell tall" in {
    val runner = paletteRunner(AppConfig.default.withInterfaceDensity(InterfaceDensity.Compact))
    val box    = itemBoxes(runner, itemTargetRows = 1).headOption.getOrElse(fail("no item"))

    box.rect.height shouldBe 1.0
  }
