package com.serenity.command

import com.serenity.command.menu.{MenuEntry, MenuSpec}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ConfigFileFormat, ConfigRegistry}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** With `ui.palette.section_headings` on (the default), the command picker groups its results under a heading per
  * section -- File, Edit, View, Project, Settings -- in the order of each section's best result, so the top result
  * stays first. Off, it lists them exactly as today.
  */
class PaletteSectionHeadingsSpec extends AnyFlatSpec with Matchers:

  given Balance                   = Balance.default
  given registry: CommandRegistry = CommandRegistry.default

  private def runner(config: AppConfig) = CommandRunner.empty.activate(registry, config)

  private def searched(query: String, config: AppConfig = AppConfig.conventional): ListPicker =
    val opened = CommandPicker.opened(runner(config), registry)
    ListPickerSearch.refreshed(opened.copy(query = Some(TextField.of(query))), AppState.initial)

  private def choices(picker: ListPicker): Vector[ListChoice] =
    picker.items.toOption.map(_.items.toVector).getOrElse(Vector.empty)

  private val off = AppConfig.conventional.withPaletteSectionHeadings(false)

  "With headings off, the picker" should "list its results exactly as the palette ranks them" in {
    val searched = runner(off).updateSearchTerm("line")
    val ranked = searched.visibleItems.collect {
      case CommandSurfaceItem.CommandItem(command, _)    => command.label
      case setting: CommandSurfaceItem.SettingSearchItem => setting.label
      case group: CommandSurfaceItem.GroupItem => searched.settingsGroupBreadcrumbLabels(group.id).mkString(" > ")
    }

    choices(this.searched("line", off)).map(_.label) shouldBe ranked.toVector
    choices(this.searched("line", off)).flatMap(_.section) shouldBe empty
  }

  /** Weak for grouping: a command whose name and label the query matches less than a substring does, however well its
    * description matches, since nothing shown on the row says why it is there.
    */
  private def isWeak(choice: ListChoice, term: String): Boolean =
    !choice.action.name.startsWith("open-settings-at:") &&
      !CommandRunnerSearch.fuzzyScore(term, choice.action.label).exists(_ >= 700.0) &&
      !CommandRunnerSearch.isExactCommandMatch(choice.action, term)

  "With headings on, the picker" should "keep each section's strong results together, sections in the order of their best" in {
    val grouped   = choices(searched("line")).filterNot(_.section.contains(CommandPicker.OtherMatches))
    val sections  = grouped.map(_.section.getOrElse(fail("every choice has a section")))
    val firstSeen = sections.distinct

    sections shouldBe firstSeen.flatMap(section => sections.filter(_ == section))
    firstSeen shouldBe choices(searched("line", off)).filterNot(isWeak(_, "line")).map(_.action.category.label).distinct
  }

  it should "lead with the section of its best result" in {
    val best = choices(searched("line", off)).headOption.getOrElse(fail("no results"))

    best.label shouldBe "Go to Line"
    choices(searched("line")).headOption.flatMap(_.section) shouldBe Some(best.action.category.label)
  }

  it should "list weak matches after every strong one, under Other matches, in ranked order" in {
    val (strong, weak) = choices(searched("line")).span(!_.section.contains(CommandPicker.OtherMatches))

    weak should not be empty
    weak.map(_.section).distinct shouldBe Vector(Some(CommandPicker.OtherMatches))
    strong.exists(isWeak(_, "line")) shouldBe false
    weak.forall(isWeak(_, "line")) shouldBe true
    weak.map(_.label) shouldBe choices(searched("line", off)).filter(isWeak(_, "line")).map(_.label)
  }

  it should "list a command matched only in its description under Other matches, after the ones whose names match" in {
    def sectionOf(listed: Vector[ListChoice], label: String): Option[String] =
      listed.find(_.label == label).flatMap(_.section)

    val line = choices(searched("line"))
    List("Cut", "Copy").foreach(label => sectionOf(line, label) shouldBe Some(CommandPicker.OtherMatches))
    List("Change Line Ending", "Toggle Line Numbers").foreach(label =>
      sectionOf(line, label) should not be Some(CommandPicker.OtherMatches)
    )

    val save = choices(searched("save"))
    val describedOnly =
      save.filter(_.action.label.toLowerCase.contains("session")).filterNot(_.action.label.toLowerCase.contains("save"))
    describedOnly should not be empty
    describedOnly.foreach(choice => choice.section shouldBe Some(CommandPicker.OtherMatches))
    sectionOf(save, "Save") shouldBe Some("File")
    sectionOf(save, "Open Theme Creator") shouldBe Some(CommandPicker.OtherMatches)
    val settingHits = save.filter(_.action.name.startsWith("open-settings-at:"))
    settingHits should not be empty
    settingHits.foreach(hit => hit.section shouldBe Some(CommandCategory.Settings.label))
  }

  it should "list a command matched only by its hidden id under Other matches" in {
    val tog = choices(searched("tog"))
    val idOnly =
      tog.filter(choice => choice.action.name.startsWith("toggle-") && !choice.label.toLowerCase.contains("tog"))
    val labelled = tog.filter(_.label.toLowerCase.startsWith("toggle"))

    idOnly should not be empty
    idOnly.foreach(choice => choice.section shouldBe Some(CommandPicker.OtherMatches))
    labelled should not be empty
    labelled.foreach(choice => choice.section should not be Some(CommandPicker.OtherMatches))
  }

  it should "keep a command whose id the query names exactly as strong, listing it first" in {
    List("select-all", "save-as", "open-folder").foreach { id =>
      choices(searched(id)).headOption.map(_.action.name) shouldBe Some(id)
    }
  }

  it should "keep a weak match's category in its hint, as Other matches does not name it" in {
    val weak = choices(searched("line")).find(_.section.contains(CommandPicker.OtherMatches)).getOrElse(fail("no weak"))

    weak.hint.exists(_.startsWith(weak.action.category.label)) shouldBe true
  }

  it should "keep the same results, the top one still first" in {
    val grouped = choices(searched("line"))
    val ranked  = choices(searched("line", off))

    grouped.map(_.label).sorted shouldBe ranked.map(_.label).sorted
    grouped.headOption.map(_.label) shouldBe ranked.headOption.map(_.label)
  }

  it should "keep each section's own results in their ranked order" in {
    val grouped = choices(searched("line"))
    val ranked  = choices(searched("line", off))
    grouped.flatMap(_.section).distinct.filterNot(_ == CommandPicker.OtherMatches).foreach { section =>
      grouped.filter(_.section.contains(section)).map(_.label) shouldBe
        ranked.filterNot(isWeak(_, "line")).filter(_.action.category.label == section).map(_.label)
    }
  }

  it should "leave the category out of a command's hint, as its heading names it" in {
    choices(searched("save")).find(_.label == "Save").flatMap(_.hint) shouldBe Some("ctrl+s")
    choices(searched("save", off)).find(_.label == "Save").flatMap(_.hint) shouldBe Some("File  ctrl+s")
  }

  "Before anything is typed, the picker" should "list its sections in the menu bar's order, Settings last" in {
    val sections = choices(searched("")).flatMap(_.section).distinct
    val order    = List("File", "Edit", "View", "Project", "Settings")

    sections shouldBe order.filter(sections.contains)
    sections.lastOption shouldBe Some("Settings")
  }

  it should "list each section's entries as its menu does, ahead of the commands no menu holds" in {
    val menuOrder = menuCommandOrder(MenuSpec.forOs("linux").menus.flatMap(_._2))
    val listed    = choices(searched(""))

    listed.headOption.map(_.action.name) shouldBe Some("new")
    listed.groupBy(_.section).values.foreach { inSection =>
      val ranks = inSection.map(choice => menuOrder.indexOf(CommandId(choice.action.name))).map {
        case -1   => Int.MaxValue
        case rank => rank
      }
      ranks shouldBe ranks.sorted
    }
  }

  it should "lead with up to five recent commands under Recent, most recent first, listed once" in {
    val used   = registry.getAllCommands.filter(_.category != CommandCategory.Settings).take(6)
    val usage  = used.zipWithIndex.map((command, generation) => CommandId(command.name) -> (generation + 1)).toMap
    val opened = CommandPicker.opened(runner(AppConfig.conventional).copy(commandUsage = usage), registry)
    val listed = choices(opened)
    val recent = listed.takeWhile(_.section.contains(CommandPicker.Recent))

    recent.map(_.action.name) shouldBe used.reverse.take(5).map(_.name).toVector
    listed.drop(recent.size).map(_.action.name) should contain noElementsOf recent.map(_.action.name)
  }

  it should "have no Recent section without history" in {
    choices(searched("")).flatMap(_.section) should not contain CommandPicker.Recent
  }

  "The picker's composition" should "put a muted, unselectable heading above each section's first shown result" in {
    val picker = ListPicker
      .of(
        "Commands",
        Vector(
          choice("Save", "File"),
          choice("Save As", "File"),
          choice("Split Pane", "View")
        ),
        ListPicker.NoMatches
      )
    val boxes    = planFor(picker).paintBoxes
    val headings = boxes.filter(box => box.text.exists(Set("File", "View")) && box.actionId.isEmpty)

    headings.flatMap(_.text) shouldBe List("File", "View")
    headings.map(_.tone).distinct shouldBe List(OverlayTone.Muted)
    headings.map(_.kind).distinct shouldBe List(SurfacePaintKind.Heading)
    headings.map(_.bold).distinct shouldBe List(true)
    rowOf(boxes, "File") should be < rowOf(boxes, "Save")
    rowOf(boxes, "Save As") should be < rowOf(boxes, "View")
    rowOf(boxes, "View") should be < rowOf(boxes, "Split Pane")
  }

  it should "leave a picker whose choices have no sections as it was" in {
    val plain = ListPicker.of("Pick", Vector(ListChoice("One", None, cmd("one"))), ListPicker.NoMatches)

    planFor(plain).paintBoxes.flatMap(_.text) should not contain "File"
  }

  it should "count heading rows in the frame's height, half a row of air above each later one on pixels" in {
    val withSections = ListPicker.of(
      "Commands",
      Vector(choice("Save", "File"), choice("Split Pane", "View")),
      ListPicker.NoMatches
    )
    val without = ListPicker.of(
      "Commands",
      Vector(choice("Save", "File").copy(section = None), choice("Split Pane", "View").copy(section = None)),
      ListPicker.NoMatches
    )
    val wrap = ModalWrap.ofContent(60)

    // Two heading rows, and half a row above the second, rounded up to a whole row of frame.
    ListPickerComposition.frameHeight(withSections, wrap) shouldBe ListPickerComposition.frameHeight(without, wrap) + 3
    ListPickerComposition.frameHeight(withSections, wrap, cellGrid = true) shouldBe
      ListPickerComposition.frameHeight(without, wrap, cellGrid = true) + 2
  }

  "A later heading" should "have half a row of air above it on a surface that draws in pixels, and none on a cell grid" in {
    val picker = ListPicker.of(
      "Commands",
      Vector(choice("Save", "File"), choice("Save As", "File"), choice("Split Pane", "View")),
      ListPicker.NoMatches
    )
    def gapAbove(heading: String, after: String, cellGrid: Boolean): Double =
      val boxes = ModalSurfaceComposition
        .forModal(Modal.ListPicker(picker), LayoutRect(0, 0, 60, 24), 1, cellGrid = cellGrid)
        .getOrElse(fail("no plan"))
        .paintBoxes
      rowOf(boxes, heading) - (rowOf(boxes, after) + 1.0)

    gapAbove("View", "Save As", cellGrid = false) shouldBe 0.5
    gapAbove("View", "Save As", cellGrid = true) shouldBe 0.0
  }

  it should "keep every row inside a short frame, the highlighted choice among them" in {
    val many = ListPicker
      .of("Commands", Vector.tabulate(8)(i => choice(s"C$i", if i < 4 then "File" else "View")), ListPicker.NoMatches)
    val boxes = ModalSurfaceComposition
      .forModal(Modal.ListPicker(many), LayoutRect(0, 0, 60, 9), 1)
      .getOrElse(fail("expected a composition"))
      .paintBoxes
    val content = SurfaceFrameLayout(LayoutRect(0, 0, 60, 9)).contentRect

    all(boxes.map(box => box.rect.y + box.rect.height)) should be <= (content.y + content.height).toDouble
    boxes.exists(_.text.exists(_.startsWith("C0"))) shouldBe true
  }

  "ui.palette.section_headings" should "be on by default" in {
    AppConfig.conventional.surfaceConfig.paletteSectionHeadings shouldBe true
  }

  it should "be a registered setting that reads back from the config file" in {
    val field  = ConfigRegistry.fields.find(_.key == "ui.palette.section_headings").getOrElse(fail("not registered"))
    val parsed = ConfigFactory.parseString(ConfigFileFormat.render(off))

    field
      .readValue(AppConfig.conventional, parsed.getValue(field.key))
      .map(_.surfaceConfig.paletteSectionHeadings) shouldBe
      Some(false)
  }

  it should "follow a change of the setting while the runner is open" in {
    runner(AppConfig.conventional).updateInputItems(off).sectionHeadings shouldBe false
  }

  "The settings tree" should "offer the switch under Interface Layout" in {
    runner(AppConfig.conventional).submenuItems("settings-interface-layout").map(_.id) should contain(
      "palette-section-headings"
    )
  }

  private def menuCommandOrder(entries: List[MenuEntry]): List[CommandId] =
    entries.flatMap {
      case MenuEntry.Item(id)             => List(id)
      case MenuEntry.Submenu(_, children) => menuCommandOrder(children)
      case _                              => Nil
    }

  private def cmd(name: String): Command =
    Command.typed(
      name,
      name,
      CommandIntent.Session(SessionIntent.OpenNamedSession(com.serenity.session.SessionId(name)))
    )

  private def choice(label: String, section: String): ListChoice =
    ListChoice(label, None, cmd(label), columns = true, section = Some(section))

  private def planFor(picker: ListPicker): ResolvedSurfaceComposition =
    ModalSurfaceComposition.forModal(Modal.ListPicker(picker), LayoutRect(0, 0, 60, 24), 1).getOrElse(fail("no plan"))

  private def rowOf(boxes: List[SurfacePaintBox], text: String): Double =
    boxes
      .find(box => box.text.contains(text) || box.segments.headOption.exists(_.text == text))
      .map(_.rect.y)
      .getOrElse(fail(s"no box for $text"))
