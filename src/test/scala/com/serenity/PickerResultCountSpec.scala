package com.serenity

import com.serenity.command.{Command, CommandIntent, CommandPicker, CommandRegistry, CommandRunner, SessionIntent}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ConfigFileFormat, ConfigRegistry}
import com.serenity.rope.Balance
import com.serenity.session.SessionId
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** While a query narrows a counting picker, the right end of its query row says how many results it matched, muted, and
  * the query field stops short of it (`ui.palette.result_count`, on unless turned off).
  */
class PickerResultCountSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val frame = LayoutRect(0, 0, 60, 14)

  private def command(name: String): Command =
    Command.typed(name, name, CommandIntent.Session(SessionIntent.OpenNamedSession(SessionId(name))))

  private def choices(n: Int): Vector[ListChoice] =
    Vector.tabulate(n)(i => ListChoice(s"Choice $i", None, command(s"c$i")))

  private def picker(query: String, n: Int, countResults: Boolean = true): ListPicker =
    ListPicker("Commands", com.serenity.ui.widget.Loadable.Loading(), query = Some(TextField.of(query)))
      .withChoices(choices(n), ListPicker.NoMatches)
      .copy(countResults = countResults)

  private def boxes(p: ListPicker): List[SurfacePaintBox] =
    ModalSurfaceComposition
      .forModal(Modal.ListPicker(p), frame, 1)
      .getOrElse(fail("expected a composition"))
      .paintBoxes

  private def queryBox(p: ListPicker): SurfacePaintBox =
    boxes(p).find(_.kind == SurfacePaintKind.TextInput).getOrElse(fail("no query box"))

  private def countBox(p: ListPicker): Option[SurfacePaintBox] =
    val queryRowY = queryBox(p).rect.y
    boxes(p).find(box => box.kind == SurfacePaintKind.Text && box.rect.y == queryRowY)

  private def headerBox(p: ListPicker): SurfacePaintBox =
    boxes(p).find(_.text.contains("Commands")).getOrElse(fail("no header"))

  "A counting picker" should "end its query row with a muted count of what the query matched" in {
    val p     = picker("ch", 3)
    val count = countBox(p).getOrElse(fail("no count"))

    count.segments.map(_.text) shouldBe List("3 results")
    count.segments.map(_.tone) shouldBe List(OverlayTone.Muted)
    count.layout match
      case SurfacePaintLayout.List(_, parts) =>
        parts.trailing.map(_.text) shouldBe Some("3 results")
        parts.title.text shouldBe ""
      case other => fail(s"the count should right-align as a list row's trailing part, not $other")
    count.rect.right shouldBe headerBox(p).rect.right
  }

  it should "say one result in the singular" in {
    countBox(picker("ch", 1)).map(_.segments.map(_.text)) shouldBe Some(List("1 result"))
  }

  it should "say at least, when the list was cut short of everything the query matched" in {
    val p = picker("ch", 12).copy(countIsLowerBound = true)

    countBox(p).map(_.segments.map(_.text)) shouldBe Some(List("12+ results"))
  }

  it should "stop the query field a cell short of the count, so the caret never runs under it" in {
    val p     = picker("ch", 12)
    val count = countBox(p).getOrElse(fail("no count"))

    queryBox(p).rect.right shouldBe (count.rect.x - 1)
    count.rect.width shouldBe "12 results".length.toDouble
  }

  it should "leave the choices where they are, the count sharing the query's row" in {
    def firstChoiceY(p: ListPicker): Double =
      boxes(p).find(_.text.contains("Choice 0")).map(_.rect.y).getOrElse(fail("no first choice"))

    firstChoiceY(picker("ch", 3)) shouldBe firstChoiceY(picker("ch", 3, countResults = false))
  }

  it should "not count before anything is typed" in {
    countBox(picker("", 3)) shouldBe None
    queryBox(picker("", 3)).rect.right shouldBe headerBox(picker("", 3)).rect.right
  }

  it should "not count when nothing matched, as the empty message already says so" in {
    countBox(picker("zz", 0)) shouldBe None
  }

  "A picker that does not count" should "keep its full-width query row" in {
    val p = picker("ch", 3, countResults = false)

    countBox(p) shouldBe None
    queryBox(p).rect.right shouldBe headerBox(p).rect.right
  }

  "ui.palette.result_count" should "be on by default" in {
    AppConfig.conventional.surfaceConfig.paletteResultCount shouldBe true
  }

  it should "be a registered setting that reads back from the config file" in {
    val field  = ConfigRegistry.fields.find(_.key == "ui.palette.result_count").getOrElse(fail("not registered"))
    val off    = AppConfig.conventional.withPaletteResultCount(false)
    val parsed = ConfigFactory.parseString(ConfigFileFormat.render(off))

    field.readValue(AppConfig.conventional, parsed.getValue(field.key)).map(_.surfaceConfig.paletteResultCount) shouldBe
      Some(false)
  }

  "The command picker" should "count its results as the setting says" in {
    given registry: CommandRegistry = CommandRegistry.default
    def opened(config: AppConfig)   = CommandPicker.opened(CommandRunner.empty.activate(registry, config), registry)

    opened(AppConfig.conventional).countResults shouldBe true
    opened(AppConfig.conventional.withPaletteResultCount(false)).countResults shouldBe false
  }

  it should "count at least, not exactly, once a query reaches the palette's result cap" in {
    given registry: CommandRegistry = CommandRegistry.default
    val opened = CommandPicker.opened(CommandRunner.empty.activate(registry, AppConfig.conventional), registry)
    def searched(query: String) =
      ListPickerSearch.refreshed(opened.copy(query = Some(TextField.of(query))), AppState.initial)

    searched("sa").countIsLowerBound shouldBe true
    searched("toggle full screen").countIsLowerBound shouldBe false
  }

  it should "follow a change of the setting while the runner is open" in {
    val registry = CommandRegistry.default
    val runner   = CommandRunner.empty.activate(registry, AppConfig.conventional)

    runner.updateInputItems(AppConfig.conventional.withPaletteResultCount(false)).resultCount shouldBe false
  }

  "The settings tree" should "offer the switch under Interface Layout" in {
    given registry: CommandRegistry = CommandRegistry.default
    val runner                      = CommandRunner.empty.activate(registry, AppConfig.conventional)

    runner.submenuItems("settings-interface-layout").map(_.id) should contain("palette-result-count")
  }
