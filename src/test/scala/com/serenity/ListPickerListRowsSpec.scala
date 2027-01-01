package com.serenity

import com.serenity.command.*
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, InterfaceDensity, ListRowShape}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ListPickerListRowsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val frame = LayoutRect(0, 0, 60, 30)

  private def command(name: String): Command =
    Command.typed(name, name, CommandIntent.Edit(EditIntent.Copy))

  private val copy =
    ListChoice("Copy", Some("Copy the selection."), command("copy"), hint = Some("ctrl+c"), columns = true)
  private val paste =
    ListChoice("Paste", Some("Paste the clipboard."), command("paste"), hint = Some("ctrl+v"), columns = true)

  private val refused =
    ListChoice(
      "Cut",
      Some("Cut the selection."),
      command("cut"),
      disabledReason = Some("Needs a selection."),
      columns = true
    )

  private val hintedOnly = ListChoice("Save", Some("Save the current file."), command("save"), hint = Some("ctrl+s"))

  private def plan(
    choices: List[ListChoice],
    shape: ListRowShape,
    cellGrid: Boolean = false
  ): ResolvedSurfaceComposition =
    ModalSurfaceComposition
      .forModal(
        Modal.ListPicker(ListPicker.of("Commands", choices, "None")),
        frame,
        1,
        listRowShape = shape,
        cellGrid = cellGrid
      )
      .getOrElse(fail("expected a composition"))

  private def choiceBoxes(composition: ResolvedSurfaceComposition): List[SurfacePaintBox] =
    composition.paintBoxes.filter(_.actionId.exists(id => ListPickerComposition.choiceIndex(id.value).isDefined))

  "A command picker choice" should "paint as a one-line list row with its label, muted detail and hint" in {
    val box = choiceBoxes(plan(List(copy), ListRowShape.OneLine)).headOption.getOrElse(fail("no choice"))

    box.layout shouldBe SurfacePaintLayout.List(
      ListRowShape.OneLine,
      ListRowParts(
        title = OverlaySegment("Copy"),
        description = Some(OverlaySegment("Copy the selection.", tone = OverlayTone.Muted)),
        trailing = Some(OverlaySegment("ctrl+c", tone = OverlayTone.Muted))
      )
    )
    box.rect.height shouldBe 1.0
  }

  it should "paint as a two-line list row three cells tall, the next choice starting beneath it" in {
    val boxes = choiceBoxes(plan(List(copy, paste), ListRowShape.TwoLine))

    boxes.map(_.layout).collect { case SurfacePaintLayout.List(shape, _) => shape } shouldBe
      List(ListRowShape.TwoLine, ListRowShape.TwoLine)
    boxes.map(_.rect.height) shouldBe List(3.0, 3.0)
    boxes.map(_.rect.y).sliding(2).collect { case List(first, second) => second - first }.toList shouldBe List(3.0)
  }

  it should "keep a two-line row two cells tall on a cell grid" in {
    val boxes = choiceBoxes(plan(List(copy, paste), ListRowShape.TwoLine, cellGrid = true))

    boxes.map(_.rect.height) shouldBe List(2.0, 2.0)
    boxes.map(_.rect.y).sliding(2).collect { case List(first, second) => second - first }.toList shouldBe List(2.0)
  }

  it should "show a refused choice's reason as its description, under a muted title" in {
    val box = choiceBoxes(plan(List(refused), ListRowShape.TwoLine)).headOption.getOrElse(fail("no choice"))

    box.layout match
      case SurfacePaintLayout.List(_, parts) =>
        parts.title shouldBe OverlaySegment("Cut", tone = OverlayTone.Muted)
        parts.description.map(_.text) shouldBe Some("Needs a selection.")
        parts.trailing shouldBe None
      case other => fail(s"expected a list row, got $other")
  }

  "A choice from another picker" should "keep its columns whatever the list row shape" in {
    val box = choiceBoxes(plan(List(hintedOnly), ListRowShape.TwoLine)).headOption.getOrElse(fail("no choice"))

    box.layout shouldBe SurfacePaintLayout.Columns
    box.rect.height shouldBe 1.0
  }

  "ModalSurfaceComposition.forState" should "take the command picker's row shape from ui.list_rows and the density" in {
    def shapeIn(config: AppConfig): Option[ListRowShape] =
      val state = AppState.initial(config)
      ModalSurfaceComposition
        .forState(Modal.ListPicker(ListPicker.of("Commands", List(copy), "None")), frame, state)
        .flatMap(composition => choiceBoxes(composition).headOption)
        .map(_.layout)
        .collect { case SurfacePaintLayout.List(shape, _) => shape }

    shapeIn(AppConfig.default) shouldBe Some(ListRowShape.TwoLine)
    shapeIn(AppConfig.default.withInterfaceDensity(InterfaceDensity.Compact)) shouldBe Some(ListRowShape.OneLine)
  }

  "CommandPicker.choices" should "put a command's category ahead of its key while searching, and not otherwise" in {
    given registry: CommandRegistry = CommandRegistry.default
    val runner = CommandRunner.empty.activate(registry, AppConfig.default.withPaletteSectionHeadings(false))
    def goToLine(term: String): Option[ListChoice] =
      CommandPicker.choices(runner, registry, term).find(_.label == "Go to Line")

    goToLine("go to line").flatMap(_.hint) shouldBe Some("Edit  ctrl+g")
    goToLine("").flatMap(_.hint) shouldBe Some("ctrl+g")
  }

  "A two-line command picker" should "grow its frame to fit its eight choices" in {
    val eight  = (1 to 8).toList.map(i => copy.copy(label = s"Copy $i", action = command(s"copy-$i")))
    val picker = ListPicker.of("Commands", eight, "None")
    val wrap   = ModalWrap.ofContent(58, TextMeasure.Cells)

    ListPickerComposition.frameHeight(picker, wrap, ListRowShape.TwoLine) shouldBe
      ListPickerComposition.frameHeight(picker, wrap, ListRowShape.OneLine) + 16
    ListPickerComposition.frameHeight(picker, wrap, ListRowShape.TwoLine, cellGrid = true) shouldBe
      ListPickerComposition.frameHeight(picker, wrap, ListRowShape.OneLine, cellGrid = true) + 8
  }

  it should "show only the choices that fit a capped frame, keeping the highlighted one in view" in {
    val eight       = (1 to 8).toList.map(i => copy.copy(label = s"Copy $i", action = command(s"copy-$i")))
    val picker      = ListPicker.of("Commands", eight, "None")
    val highlighted = picker.copy(items = picker.items.map(_.select(5, ListPickerComposition.VisibleRows)))
    // Title and choices only: 2 border rows, the title, the gap row, then room for three two-line choices of 3 cells.
    val capped = LayoutRect(0, 0, 60, 2 + 1 + 1 + 9)
    val shown = choiceBoxes(
      ModalSurfaceComposition
        .forModal(Modal.ListPicker(highlighted), capped, 1, listRowShape = ListRowShape.TwoLine)
        .getOrElse(fail("expected a composition"))
    )

    shown.flatMap(_.actionId).flatMap(id => ListPickerComposition.choiceIndex(id.value)) shouldBe List(3, 4, 5)
    shown.lastOption.map(_.selected) shouldBe Some(true)
    shown.map(_.rect.height) shouldBe List(3.0, 3.0, 3.0)
  }

  "A command picker on a surface that draws in pixels" should "start its choices half a cell below the field above" in {
    def firstChoiceY(cellGrid: Boolean) =
      choiceBoxes(plan(List(copy, paste), ListRowShape.OneLine, cellGrid)).headOption.map(_.rect.y)

    firstChoiceY(cellGrid = false) shouldBe firstChoiceY(cellGrid = true).map(_ + 0.5)
  }

  it should "grow by one whole row for the gap, its half cells above and below the choices" in {
    val picker = ListPicker.of("Commands", List(copy, paste), "None")
    val wrap   = ModalWrap.ofContent(58, TextMeasure.Cells)

    ListPickerComposition.frameHeight(picker, wrap, ListRowShape.OneLine, cellGrid = false) shouldBe
      ListPickerComposition.frameHeight(picker, wrap, ListRowShape.OneLine, cellGrid = true) + 1
  }
